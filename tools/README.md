# Development tools

Production build and maintenance scripts live here. Test programs live in
[`tests/`](../tests/); the native host and Rust compiler contracts are
documented in [`tests/native/`](../tests/native/README.md).

| Tool | Purpose |
| --- | --- |
| `build-native.sh` | Build the Go-hosted native compiler (`npm run build:native`). |
| `build-native.mjs` | Bootstrap the Rust-hosted compiler; optionally verify self-hosting (`npm run build:native:rust`). |
| `embed-native-runtime.mjs` | Generate Rust FFI modules from the runtime sources before building the JS host. |
| `compare-native.mjs` | Compare native and JS generation over an existing TAST corpus. |
| `gen-readme-charts.mjs` | Regenerate README benchmark charts from the recorded benchmark tables. |
| `modtest-runner.mjs` | Run the selected sibling `purust-*` package tests through `bin/modtest`. |

`native-workspace.mjs` provides shared TAST compiler discovery and workspace
setup. `command-runner.mjs` owns subprocess groups and interruption handling;
`test-process.mjs` adds test labels and failure reporting. `test-selection.mjs`
parses and selects sibling package tests.

The compiler fixture suite is available through `bin/test`. It stops on the
first failure; `bin/test --keep-going` records all failures in
`tests/runner/failures.txt`. `bin/test-audit.sh` remains an alias for that mode.
Use `--help` on either test entry point to inspect its options.

`test-native.mjs` forwards to `tests/native/smoke.mjs` for existing
`altbak.pub` qualification scripts. The `test-native-*` symlinks keep their
dynamic contract-test paths working; edit the canonical files in
`tests/native/compiler/`.
