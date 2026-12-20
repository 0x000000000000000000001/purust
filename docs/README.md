# Documentation

Choose a guide for your task. These pages describe this checkout of `purust`.

## Using purust

| Task | Guide |
| --- | --- |
| Build `purust` and compile your first executable | [Quickstart](quickstart.md) |
| Install or develop reproducibly with Nix (Rust + Spago + LSP) | [Nix](nix.md) |
| Use PureScript libraries (`purust-*` ports & `extraPackages`) | [Libraries](libraries.md) |
| Move an existing JS or Go PureScript project to Rust | [Migration](migration.md#from-a-javascript-project) |
| Write idiomatic Rust FFI modules (`pub fn`, `pub async fn`, structs, `Result`/`Option`) | [Idiomatic Rust FFI](ffi-idiomatic.md) |
| Wrap `&mut`, consuming `self`, and scoped Rust resources without `unsafe` | [FFI ownership & linearity](ffi-ownership.md) |
| Low-level prefixed Rust FFI ABI and root `Cargo.toml` crates | [Rust FFI reference](ffi.md) |
| Understand UTF-16 PureScript strings and chars in Rust | [String representation](string-representation.md) |
| Browse minimal and FFI examples | [Hello World](../examples/hello-world/README.md) · [Hello FFI](../examples/hello-ffi/README.md) · [FFI session](../examples/ffi-session/README.md) ([all examples](../examples/README.md)) |
| Look up CLI commands, flags, or environment variables | [CLI reference](cli.md) |
| Understand automatic 3-tier CPU/GPU routing, `--explain-routing`, and `--no-gpu` | [Adaptive CPU and GPU routing](adaptive-routing.md) |
| Check current limitations or diagnose an error | [Limitations](limitations.md) · [Troubleshooting & FAQ](troubleshooting.md) |

## Development and verification

For contributors working on the compiler, runtime crates, or `purust-*` library ports:

| Task | Guide |
| --- | --- |
| Build native, JS, and self-hosted Rust hosts | [Bootstrap](bootstrap.md) |
| Repository layout and development workflow | [Development](development.md) · [Conventions](conventions.md) |
| Choose and run compiler, runtime, and library tests | [Testing](testing.md) |
| Measure benchmarks and CI regression guardrails | [Benchmark protocol](benchmark-protocol.md) |
| Review supported interfaces and release process | [Publication scope](publication-scope.md) · [Release quickstart](release-quickstart.md) · [Release process](release.md) |
| Inspect dated qualification results | [Quality record](quality.md) |

## Compiler internals

Technical references for compiler maintainers:

| Area | Reference |
| --- | --- |
| Compilation pipeline and design | [Architecture overview](architecture-overview.md) |
| Module responsibilities (1:1 map of `src/`) | [Module map](internals/module-map.md) |
| Historical notes | [Archive](archive/README.md) |

## Keeping these guides current

Link new pages here and run `npm run check:docs` to verify relative links,
heading anchors, `package.json` `files`, and 1:1 `docs/internals/module-map.md`
coverage against `src/**/*.purs`. Use the
[altbak.pub Rust baselines](https://github.com/0x000000000000000000001/altbak.pub#rust)
as the official performance reference.
