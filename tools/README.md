# Development tools

Production build, quality, release, and maintenance scripts live here.
Test suites live in [`tests/`](../tests/); native host and Rust compiler
contracts are documented in [`tests/native/`](../tests/native/README.md).

## Build and bootstrap

| Tool | Purpose |
| --- | --- |
| `build-native.sh` | Build the autonomous self-hosted Rust native compiler (`npm run build:native`). |
| `build-native-go.sh` | Build the Go-hosted native compiler fallback (`npm run build:native:go`). |
| `build-native.mjs` | Bootstrap the Rust-hosted compiler and optionally verify self-hosting (`npm run build:native:rust`). |
| `embed-native-runtime.mjs` | Sync `src/Purust/Version.purs` and embed runtime sources before compiling the JS host. |
| `compare-native.mjs` | Compare native and JS Rust emission byte-for-byte over a TAST corpus. |
| `fetch-native-deps.mjs` | Fetch pinned `mu`, `purescript-backend-optimizer`, and native host toolchains from `bootstrap-sources.json` (used in CI and release workflows). |
| `fetch-purust-libs.mjs` | Fetch pinned sibling `purust-*` FFI packages for CI qualification and benchmark guardrails. |

## Quality, docs, and release

| Tool | Purpose |
| --- | --- |
| `check-conventions.mjs` | Enforce repository maintainability rules: module headers, `CodeGen` hub ceiling, module size baseline (`conventions-baseline.json`), no stray `tools/` symlinks, no ephemeral `wave*` test names. |
| `check-docs.mjs` | Verify all relative Markdown links, heading anchors, `package.json` `files` entries, and 1:1 `docs/internals/module-map.md` coverage. |
| `sync-docs.mjs` | Keep versioned release snippets (`README.md`, `docs/publication-scope.md`, `install.sh`) synchronized with `package.json`. |
| `release-smoke.mjs` | End-to-end release smoke check (`--version`, `--help`, `purust init` in `--dev` and `--threaded`, `examples/hello-world`, `examples/hello-ffi`). |
| `ci-benchmark-guard.mjs` | Run the 3-layer CI compile-time, code-size, oracle, and noise-resistant runtime guardrail against `altbak.pub` (`ci-benchmark-baseline.json`). |
| `gen-readme-charts.mjs` | Regenerate the README benchmark SVG charts from the published `altbak.pub` results. |

## Test runners and shared helpers

| Tool | Purpose |
| --- | --- |
| `modtest-runner.mjs` | Run selected sibling `purust-*` package tests through `bin/modtest`. |
| `test-native.mjs` | Stable entrypoint forwarding to `tests/native/smoke.mjs` for external qualification scripts. |
| `native-workspace.mjs` | Shared TAST compiler discovery and temporary workspace setup. |
| `command-runner.mjs` | Subprocess group management and clean signal handling. |
| `test-process.mjs` | Labeled test execution and formatted failure output. |
| `test-selection.mjs` | CLI filtering for sibling package test runs. |

The compiler fixture suite is exposed through `bin/test` (stop on first failure)
and `bin/test --keep-going` (collect failures in `tests/runner/failures.txt`;
`bin/test-audit.sh` aliases this mode). Run `--help` on either entrypoint to see
available flags.
