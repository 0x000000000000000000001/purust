# Working on purust

## Repository map

| Location | Responsibility |
| --- | --- |
| `src/Main.purs`, `src/Main/` | Coordinate CLI, option parsing (`Options`), `purust init` (`Init`), frontend loading, metadata preparation, optimization, and emission. |
| `src/Purust/CLI.purs` | Command-line option helpers and help text. |
| `src/Purust/Frontend/` | Embedded `mu` frontend, Spago sources, `--watch`, and host adapters. |
| `src/Purust/Ffi/` | Idiomatic Rust FFI lexer, parser, type mapper, and typed bridge generator (`Purust.IdiomaticFfi`). |
| `src/Purust/Cargo/` | Standard `Cargo.toml` parser, built-in stdlib crate catalog, FFI crate reference scanner, `Cargo.lock` sync, and workspace dependency resolution (`Toml`, `Deps`). |
| `src/Purust/Analysis/` | Global binding types, class fields, record layouts, local naming, and Perceus reuse/borrow analyses. |
| `src/Purust/Opt/` | Semantics-preserving optimization rewrites (ADT monomorphization, balanced-tree loops, fusion, defunctionalization, scalarization). |
| `src/Purust/CodeGen.purs` | Thin top-level Rust codegen orchestrator (`<= 750` lines). |
| `src/Purust/CodeGen/` | Acyclic IR analysis, specialized emitters (`Array`, `List`, `Map`, `Effect`, `Loop`, `TypeRepr`, `Expr`, `Bindings`), and `Prelude/*`. |
| `src/Purust/ListIntrinsics/` | Native `Data.List` intrinsic matching, TCO producer/consumer analysis, and Rust runtime helpers. |
| `src/Purust/MapIntrinsics/` | Native AVL, CoW, linear, and flat `Data.Map`/`Data.Set` runtime emitters. |
| `src/Purust/Workspace.purs` | Write the Cargo workspace, crate dependencies, and executable entry point. |
| `runtime/perceus_ptr/` | Production Rust pointer runtime, including its unit tests. |
| `src/Purust/Runtime.*`, `Microtasks.rs` | Embed and emit runtime sources, and run application microtasks. |
| `bin/` | Compiler and test entry points. |
| [`tools/`](../tools/README.md) | Build scripts and shared development utilities. |
| [`tests/`](../tests/README.md) | Code generation, TAST, native host and integration checks. |
| [`bench/`](../bench/README.md) | Profiling and benchmark tools. |
| `examples/` | Runnable FFI examples and ownership experiments, including rejected programs. |
| [`docs/archive/`](archive/README.md) | Historical investigation notes. |

PureScript modules keep matching `.js`, `.go` and `.rs` host FFI files beside
their `.purs` source. The compiler can run on different hosts; these are
distinct implementations, not redundant copies.

`tests/runtime/perceus_ptr` is a compatibility symlink for existing package
and benchmark runners. The canonical runtime source is `runtime/perceus_ptr`.

## Build and check

The checkout uses sibling repositories: `../../purescript-backend-optimizer`,
`../../mu` and the package overrides listed in `spago.yaml`. Native build
paths can be overridden with the environment variables in
`tools/build-native.sh`. Package tests also use sibling `../purust-*` ports.

```bash
npm ci                    # Includes the JS build via prepare
npm run build             # Rebuild bin/purust.js after source changes
npm run build:native      # Rebuild the self-hosted Rust native compiler (add --self-host for fixed-point check)
npm run check             # Conventions, docs, links, version sync, and README charts
npm run test:ci-tools     # CI, release, and check tooling unit tests
npm test                  # Code generation and FFI checks
npm run test:runtime      # Pointer runtime, local and threaded builds
npm run test:miri         # Miri UB, strict-provenance, leak, and data-race checks (requires nightly miri)
npm run test:cli          # CLI end-to-end tests across JS and native hosts
npm run check:identity    # Byte-for-byte JS vs native Rust emission identity
npm run test:tast         # Fresh TAST through generated Rust
npm run test:native       # Compare JS/native output on 150+ TAST modules, then run app
npm run release:smoke     # Release smoke test (init, idiomatic FFI, hello-world, hello-ffi)
npm run check:bench-guard # 3-layer polypurs compile-time & runtime guardrail
```

See [Codebase conventions](conventions.md) for module layering and size rules,
and [Release process](release.md) for release qualification.

Use the custom TAST compiler fork for `test:tast` (`PURS=/path/to/purs`).
The typed input preserves `ann.type`, `dataDecls`, `classDecls` and type
applications; upstream CoreFn is not interchangeable. Tests requiring the
b8x integration environment have their own explicit command and prerequisites
in [`tests/integration/`](../tests/integration/README.md).

`npm run build:native:go` builds the optional Go-hosted native compiler fallback.
Native host contract tests are documented in [`tests/native/`](../tests/native/README.md).
Use [`bench/`](../bench/README.md) for profiling; performance comparisons use
the official baselines in `polypurs/README.md`.

## Generated files

`output/`, `.spago/`, Cargo `target/` directories and `bin/purust-native` are
build products. `tools/embed-native-runtime.mjs` generates ignored Rust FFI
files before the JS build. Edit their canonical JS/runtime inputs, then
regenerate them. `src/Purust/Runtime.go` embeds the same runtime bytes for the
Go host; keep it synchronized when changing those sources.

`bin/purust.js` is versioned. Rebuild it after compiler changes; its source of
truth is `src/`.
The launcher uses `bin/purust-native` by default, or the JS bundle when
`PURUST_JS=1` is set.
