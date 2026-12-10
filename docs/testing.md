# Testing guide

Run all commands from the `purust` repository root. Build the JS host
(`npm run build`) and native host (`npm run build:native`) after compiler edits
before running host-dependent suites.

## Choose a targeted check

| Suite | Command | What it verifies |
| --- | --- | --- |
| Codebase conventions | `npm run check:conventions` | Module headers, `CodeGen` hub size & FFI ceiling, module size baseline, clean `tools/` and test names. |
| Documentation & module map | `npm run check:docs` | Relative links, heading anchors, `package.json` `files`, 1:1 `src/` coverage in `docs/internals/module-map.md`. |
| Release version sync | `node tools/sync-docs.mjs --check` | Verifies `README.md`, `docs/publication-scope.md`, and `install.sh` match `package.json`. |
| npm package surface | `npm run test:package` | `npm pack --dry-run` includes required docs/bins and excludes tests, `src/`, `runtime/`, and platform binaries. |
| Bootstrap manifest | `npm run checksums` | Validates `bootstrap-sources.json` structure and pinned commits. |
| Embedded runtime generator | `npm run test:embed` | `tools/embed-native-runtime.mjs` cleanly regenerates `Runtime.go`, `Runtime.rs`, `Version.purs`, and FFI mirrors. |
| Launcher contract | `npm run test:launcher` | `bin/purust` prefers `bin/purust-native`, honors `PURUST_JS=1`, and falls back to `bin/purust.js` when native is missing. |
| Pointer runtime (`perceus_ptr`) | `npm run test:runtime` | Rust unit tests in `runtime/perceus_ptr/` in both single-threaded (`Rc`) and `--features threaded` (`Arc`) modes. |
| Codegen & FFI unit suite | `npm run test:codegen` | 115+ focused PureScript-to-Rust codegen, optimization, reuse, Int32, UTF-16, and idiomatic FFI tests (`tests/codegen/*.mjs`). |
| CLI end-to-end suite | `npm run test:cli` | `purust init`, `--dev -o`, `--release --build`, mtime preservation, `-q`, `--verbose`, `--version`, `--help`, and JS/native parity (`tests/cli.mjs`). |
| TAST end-to-end suite | `npm run test:tast` | Fresh typed `purs` fork output compiled and executed through `purust` (`tests/tast/*.mjs`). |
| Native host parity & smoke | `npm run test:native` | Compares JS vs native host emitted Rust byte-for-byte on 150+ TAST modules and runs the compiled app (`tests/native/smoke.mjs`). |
| Native emission matrix | `node tests/native/emission.mjs` | Byte-for-byte JS vs native emission comparison across 12 compiler option scenarios. |
| Upstream PureScript passing fixtures | `./bin/test --keep-going` | Runs all 368 upstream PureScript compiler passing fixtures (`tests/purs/passing/`) through `purust` + Cargo. |
| Sibling `purust-*` library suites | `./bin/modtest --keep-going` | Executes the test suite of all 55 sibling `purust-*` Rust library ports. |
| Examples | `node examples/ffi-session/run.mjs` | Verifies rejected & accepted ownership-protocol programs in normal and `--threaded` modes (plus `examples/hello-world` and `examples/hello-ffi`). |
| Release smoke test | `npm run test:smoke` | Tests `--version`, `--help`, `purust init` (`--dev` & `--threaded`), `examples/hello-world`, and `examples/hello-ffi`. |
| CI benchmark guardrail | `npm run test:bench-guard` | 3-layer compile-time, code-size, structural sentinel, 143/143 oracle, and noise-resistant runtime check against `altbak.pub`. |
| Full local gate | `npm run test:all` | Runs conventions, docs, package, embed, launcher, runtime, codegen, CLI, TAST, and native checks sequentially. |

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
- `./bin/modtest --keep-going` runs all 55 sibling `purust-*` packages with an
  executable `bin/test` and prints a pass/fail summary.
- `tests/integration/*.mjs` targets the external `b8x` integration environment
  (see [`tests/integration/README.md`](../tests/integration/README.md)).
