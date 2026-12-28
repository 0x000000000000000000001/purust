# Testing guide

Run all commands from the `purust` repository root. Build the JS host
(`npm run build`) and native host (`npm run build:native`) after compiler edits
before running host-dependent suites.

## Choose a targeted check

| Suite | Command | What it verifies |
| --- | --- | --- |
| Codebase conventions | `npm run check:conventions` | Module headers, `CodeGen` hub size & FFI ceiling, module size baseline, clean `tools/` and test names. |
| Documentation & module map | `npm run check:docs` | Relative links, heading anchors, `package.json` `files`, 1:1 `src/` coverage in `docs/internals/module-map.md`. |
| Release version sync | `npm run docs:check` | Verifies `README.md`, `docs/quickstart.md`, `docs/libraries.md`, `docs/migration.md`, `docs/publication-scope.md`, and `install.sh` match `package.json` and `bootstrap-sources.json`. |
| README benchmark charts | `npm run check:charts` | Verifies all 7 README SVG charts and `?v=<sha8>` cache-busting refs match `tools/gen-readme-charts.mjs`. |
| npm package surface | `npm run test:package` | `npm pack --dry-run` includes required docs/bins and excludes tests, `src/`, `runtime/`, and platform binaries. |
| Bootstrap manifest | `npm run checksums` | Validates `bootstrap-sources.json` structure and pinned commits. |
| Embedded runtime generator | `npm run test:embed` | `tools/embed-native-runtime.mjs` cleanly regenerates `Runtime.go`, `Runtime.rs`, `Version.purs`, and FFI mirrors. |
| Launcher contract | `npm run test:launcher` | `bin/purust` prefers `PURUST_NATIVE` / `bin/purust-native`, honors `PURUST_JS=1`, and falls back to `bin/purust.js` when native is missing. |
| Installer script | `npm run test:install` | `install.sh` help, `--from-file`, loopback HTTP `--base-url` SHA-256 verification, and tamper rejection. |
| CI & release tooling | `npm run test:ci-tools` | Unit tests for CI scope policy, gate inventory, artifact selection, benchmark guard, draft release reconciliation, output identity, SBOM, release preparation, and quality report merging. |
| Pointer runtime (`perceus_ptr`) | `npm run test:runtime` | Rust unit tests in `runtime/perceus_ptr/` in both single-threaded (`Rc`) and `--features threaded` (`Arc`) modes. |
| Miri UB & strict provenance | `npm run test:miri` | Runs `cargo +nightly miri` (Stacked Borrows + Tree Borrows + `-Zmiri-strict-provenance` + leak and data-race checks) on `runtime/perceus_ptr` (`local` + `threaded`), a self-contained generated runtime crate (`Rc` + `--threaded` `Arc`), and real `purust-*` library FFI crates. Requires `rustup toolchain install nightly --component miri --component rust-src`. |
| Codegen & FFI unit suite | `npm run test:codegen` | 160+ focused PureScript-to-Rust codegen, optimization, reuse, Int32, UTF-16, workspace grouping, and idiomatic FFI tests (`tests/codegen/*.mjs`). |
| CLI end-to-end suite | `npm run test:cli` | `purust init`, `--dev -o`, `--release --build`, mtime preservation, `-q`, `--verbose`, `--version`, `--help`, and JS/native parity (`tests/cli.mjs`). |
| Host output identity | `npm run check:identity` | Byte-for-byte JS-vs-native generated Rust and Cargo manifest parity across `purust init` (release, `--dev`, `--threaded`), `examples/hello-world`, and `examples/hello-ffi`. |
| TAST end-to-end suite | `npm run test:tast` | Fresh typed `purs` fork output compiled and executed through `purust` (`tests/tast/*.mjs`). |
| Native host parity & smoke | `npm run test:native` | Compares JS vs native host emitted Rust byte-for-byte on 150+ TAST modules and runs the compiled app (`tests/native/smoke.mjs`). |
| Native emission matrix | `node tests/native/emission.mjs` | Byte-for-byte JS vs native emission comparison across 12 compiler option scenarios. |
| Upstream PureScript passing fixtures (embedded `mu`) | `npm run test:passing -- --dev` | Autonomous sharded runner (`--shard I/N`, `--dev` / `--release`) executing all 309 active upstream passing fixtures via embedded `mu` with zero `purs` binary. |
| Upstream PureScript passing fixtures (TAST `purs`) | `./bin/test --keep-going` | Runs all upstream PureScript compiler passing fixtures (`tests/purs/passing/`) via the TAST `purs` fork. |
| Sibling `purust-*` library suites | `npm run test:libraries -- --verify-pins` | Autonomous sharded runner (`--shard I/N`, `--only`) executing all 57 pinned sibling `purust-*` library suites (or `./bin/modtest --keep-going`). |
| Examples | `node examples/ffi-session/run.mjs` | Verifies rejected & accepted ownership-protocol programs in normal and `--threaded` modes (plus `examples/hello-world` and `examples/hello-ffi`). |
| Release smoke test | `npm run release:smoke` | Tests `--version`, `--help`, `purust init` (`--dev`, warm mtime, `--threaded`), idiomatic FFI + invalid-arity diagnostics, and examples (direct binary or `--package <tgz> --native <bin>` offline install). |
| Release quality campaign | `npm run release:quality` | Runs the complete JSON-evidenced CI quality suite (quick default, or `--full --phase core|fixtures|libraries`). |
| CI benchmark guardrail | `npm run check:bench-guard` | 3-layer compile-time, code-size, structural sentinel, 148/148 oracle, C11 macro-40, calibrated runtime, and optional `--base-compiler` A/B check against `polypurs`. |
| Full local gate | `npm run test:all` | Runs conventions, docs, charts, package, embed, launcher, install, ci-tools, runtime, codegen, CLI, TAST, and native checks sequentially. |

## Running a single test

```bash
# Single Node test file
node --test tests/codegen/int32-semantics.mjs

# Single upstream PureScript fixture
./bin/test Fib.purs Do.purs

# Single sibling library port
./bin/modtest purust-ordered-collections

# List available passing fixtures or library packages
./bin/test --list
./bin/modtest --list
```

## Notes on `bin/test` and `bin/modtest`

- `./bin/test` auto-discovers the local typed `purs` fork (`PURUST_PURS`,
  `PURS`, `../../purescript/...`, or `~/.local/bin/purs`) and compiles fixtures
  with `--from-corefn --dev` for fast iteration. Pass `--mu` to exercise the
  embedded `mu` frontend on fixtures instead.
- `./bin/test --keep-going` records any failures in `tests/runner/failures.txt`.
- `./bin/modtest --keep-going` runs all 57 sibling `purust-*` packages with an
  executable `bin/test` and prints a pass/fail summary.
- `tests/integration/*.mjs` targets the external `b8x` integration environment
  (see [`tests/integration/README.md`](../tests/integration/README.md)).
