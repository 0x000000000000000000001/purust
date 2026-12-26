# Publication scope and compatibility policy

This page defines the supported interfaces, platforms, and toolchains for this
checkout of `purust`. For practical gaps, see [Limitations](limitations.md). For
dated verification evidence, see the [Quality record](quality.md).

## Identity

| Item | Value |
| --- | --- |
| Package | `purust` |
| Source version | [`package.json`](../package.json) (`1.2.0`) |
| Compatibility | SemVer `1.x` (CLI flags, idiomatic & legacy `.rs` FFI contracts, root `Cargo.toml` dependency integration) |
| License | MIT ([`LICENSE`](../LICENSE)) |
| Pinned inputs | [`bootstrap-sources.json`](../bootstrap-sources.json) |

## Supported CLI surface

- `purust init [dir] [--force]` project scaffolder.
- Core compilation and build flags: `--main`, `--output`, `--out`, `-o`/`--bin`,
  `--build`, `--dev`, `--release`, `--threaded`, `--single-threaded`,
  `--monomorphize`, `--watch`, `--force`, `--ffi-dir`/`--ffi`, `--cargo-toml`,
  `--spago`, `--spago-test`, `--spago-package`, `--sources`, `--from-corefn`,
  `--emit-tcorefn`, `--json-errors`, `--censor-codes`, `--strict`,
  `--rewrite-limit`, `--profile-build`, `--trace-phases`, `--verbose`,
  `-q`/`--quiet`, `-v`/`-V`/`--version`, `-h`/`--help`.
- Launcher contract: `bin/purust` executes `PURUST_NATIVE` when set, else
  `bin/purust-native` when present, honors `PURUST_JS=1`, and falls back to
  `bin/purust.js` with a stderr notice when the native binary is absent.
- Exit codes: `0` on success, `1` on CLI, frontend, codegen, or Cargo failure.

## Experimental or internal surfaces

- Exact generated crate structure, internal Rust identifiers, and inline comments
  inside `output/purust_output/`.
- Internal `.mu-cache` format and TAST/`tcorefn` JSON schema.
- Internal `purust_core` / `perceus_ptr` APIs beyond the documented FFI helpers.
- Optional Go host bootstrap fallback (`npm run build:native:go`).

## Supported platforms and toolchains

| Target | Status |
| --- | --- |
| `linux-amd64` (Ubuntu 24.04 x86_64) | Qualified release platform (CI + OIDC attestations) |
| `linux-arm64` (Ubuntu 24.04 aarch64) | Qualified release platform (CI + OIDC attestations) |
| `darwin-arm64` (macOS Apple Silicon) | Qualified release platform (CI + OIDC attestations) |
| Windows / 32-bit targets | Currently out of scope |

| Tool | Required? | Reference |
| --- | --- | --- |
| Rust (`rustc` + `cargo`) | **Yes** | Stable 1.85+ (runtime uses Rust 2024 edition) |
| PureScript frontend (`mu`) | **Embedded** | Bundled inside `purust` |
| Node.js | Optional | 22+ (JS host, npm package, and test runners) |
| Go + `gopurs` | Optional | Alternative Go host fallback (`npm run build:native:go`) |
| Typed `purs` fork | Optional | `--from-corefn` TAST fixture testing |

## Licensing and third-party notices

`purust` is licensed under the MIT License ([`LICENSE`](../LICENSE)). Third-party
attributions and license texts are tracked in [`NOTICE`](../NOTICE) and
[`THIRD_PARTY_NOTICES.md`](../THIRD_PARTY_NOTICES.md). Each `purust-*` Rust
library port is a separate repository governed by its own upstream license.
