# Development tools

Production build, CI, quality, release, and maintenance scripts live here.
Test suites live in [`tests/`](../tests/); native host and Rust compiler
contracts are documented in [`tests/native/`](../tests/native/README.md).

## Build and bootstrap

| Tool | Purpose |
| --- | --- |
| `build-native.sh` | Build the autonomous self-hosted Rust native compiler (`npm run build:native`, supports `--target <platform>` and `--self-host` Stage 1 / Stage 2 fixed-point verification). |
| `build-native-go.sh` | Build the optional Go-hosted native compiler fallback (`npm run build:native:go`). |
| `build-native.mjs` | Node.js driver for the Rust-hosted compiler build (`npm run build:native:rust`). |
| `embed-native-runtime.mjs` | Sync `src/Purust/Version.purs` and embed runtime sources before compiling the JS or native host. |
| `bootstrap-checksums.mjs` | Validate `bootstrap-sources.json` and check pinned SHA-256 checksums (`npm run checksums`). |
| `compare-native.mjs` | Compare native and JS Rust emission byte-for-byte over a TAST corpus. |
| `fetch-native-deps.mjs` | Fetch pinned native host dependencies from a manifest. |
| `fetch-purust-libs.mjs` | Fetch pinned sibling `purust-*` FFI packages for local testing. |

## Quality, docs, and checks

| Tool | Purpose |
| --- | --- |
| `check-conventions.mjs` | Enforce repository maintainability rules: module headers, `CodeGen` hub ceiling, module size baseline (`conventions-baseline.json`), no stray `tools/` symlinks, no ephemeral `wave*` test names, and zero em-dashes. |
| `check-docs.mjs` | Verify all relative Markdown links, heading anchors, `package.json` `files` entries, and 1:1 `docs/internals/module-map.md` coverage. |
| `check-package.mjs` | Verify `npm pack --dry-run` publication surface, file count, and size limits (`npm run test:package`). |
| `sync-docs.mjs` | Keep versioned release snippets (`README.md`, `docs/quickstart.md`, `docs/libraries.md`, `docs/migration.md`, `docs/publication-scope.md`, `install.sh`) synchronized with `package.json` and `bootstrap-sources.json`. |
| `gen-readme-charts.mjs` | Regenerate and verify (`--check`) all 14 README benchmark SVG charts and `?v=<sha8>` cache-busting refs. |
| `checks/check-output-identity.mjs` | Verify byte-for-byte identical generated Rust and Cargo manifests between JS and native hosts across `purust init` and examples (`npm run check:identity`). |
| `ci-benchmark-guard.mjs` | Run the 3-layer CI compile-time, code-size, oracle, C11 macro-40, calibrated runtime, and optional same-runner `--base-compiler` A/B guardrail against `altbak.pub`. |

## CI and release automation

| Tool | Purpose |
| --- | --- |
| `ci/policy.mjs` | Select CI scope (docs-only skip, quick Linux + ARM64 arch, or full 3-platform release qualification) and verify tag/lockfile/changelog alignment. |
| `ci/gates.mjs` | Declare codegen, ARM64 arch-sensitive, quick fixture, and quick library CI inventories. |
| `ci/fetch-bootstrap.mjs` | Fetch and verify pinned `mu`, `purescript-backend-optimizer`, `purescript`, `altbak.pub`, and `purust-*` libraries from `bootstrap-sources.json`. |
| `ci/select-artifact.mjs` | Select and download the highest valid non-expired GitHub Actions artifact attempt matching the current commit SHA (supports targeted job retries). |
| `ci/release-draft.mjs` | Idempotently create or reconcile a draft GitHub release with SHA-256 verification. |
| `release/release-prepare.mjs` | Package deterministic npm tarball (`purust-X.Y.Z.tgz`), verified ELF/Mach-O native binary, CycloneDX 1.6 SBOM (`release-sbom.mjs`), lockfile copies, build metadata, release notes, and `SHA256SUMS`. |
| `release/release-quality.mjs` | Execute the JSON-evidenced quality gate campaign (quick default, or `--full --phase core|fixtures|libraries` with sharding). |
| `release/release-quality-report.mjs` | Compute quality source/compiler identity and merge core + 4 fixture + 4 library shard reports into one verified `quality.json`. |
| `release/release-smoke.mjs` | End-to-end release smoke check supporting offline `--package <tgz> --native <bin> --hosts javascript,native` and direct `--bin` modes (`release-smoke.mjs` at `tools/` forwards here). |

## Test runners and shared helpers

| Tool | Purpose |
| --- | --- |
| `test-passing.mjs` | Autonomous sharded upstream PureScript passing fixture runner using embedded `mu` (`--dev` / `--release`, `--shard I/N`, shared `passing-fixtures.mjs`). |
| `test-libraries.mjs` | Autonomous sharded runner for all 57 pinned sibling `purust-*` library suites with `--verify-pins` and Cargo target pruning. |
| `run-tast-tests.mjs` | Auto-discovers the local TAST `purs` fork and runs `tests/tast/*.mjs` (`npm run test:tast`). |
| `modtest-runner.mjs` | Run selected sibling `purust-*` package tests through `bin/modtest`. |
| `test-native.mjs` | Stable entrypoint forwarding to `tests/native/smoke.mjs` for external qualification scripts. |
| `native-workspace.mjs` | Shared TAST compiler discovery and temporary workspace setup. |
| `command-runner.mjs` | Subprocess group management and clean signal handling. |
| `test-process.mjs` | Labeled test execution and formatted failure output. |
| `test-selection.mjs` | CLI filtering for sibling package test runs. |

The TAST `purs` compiler fixture runner is exposed through `bin/test` (stop on
first failure) and `bin/test --keep-going` (collect failures in
`tests/runner/failures.txt`; `bin/test-audit.sh` aliases this mode). Run
`--help` on any entrypoint to see available flags.
