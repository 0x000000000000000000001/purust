# Tests

Build the compiler host before running tests (`npm run build` for suites that
import `output/` or execute `bin/purust.js`, and `npm run build:native` for the
autonomous self-hosted Rust native binary embedding `mu`). Standalone
applications compile directly through embedded `mu` without `purs`; the `tast/`
and `native/` suites also exercise the TAST `purs` fork. Run all commands from
the repository root.

| Suite | Command | Requirements |
| --- | --- | --- |
| Conventions | `npm run check:conventions` | Node.js; validates module layout, headers, zero em-dashes, and size baseline. |
| Docs & sync | `npm run check:docs` | Node.js; validates links, anchors, `package.json`, `sync-docs`, and `module-map.md`. |
| README charts | `npm run check:charts` | Node.js; validates all 14 benchmark SVGs and `?v=<sha8>` cache-busting refs. |
| Package surface | `npm run test:package` | Node.js; validates `npm pack --dry-run` inventory and size limits. |
| Embedded runtime | `npm run test:embed` | Node.js; validates `embed-native-runtime.mjs` determinism. |
| Launcher | `npm run test:launcher` | Node.js; validates `bin/purust` host selection and fallback notice. |
| Installer script | `npm run test:install` | Node.js; validates `install.sh` offline and loopback HTTP checksum verification. |
| CI & release tools | `npm run test:ci-tools` | Node.js; validates `tools/ci/*`, `tools/release/*`, and `tools/checks/*` unit tests. |
| `codegen/` | `npm test` or `npm run test:codegen` | Node.js, Rust 1.85+, built JS modules, and sibling `purust-*` FFI packages. |
| `cli.mjs` | `npm run test:cli` | Node.js, built `bin/purust.js` / `bin/purust-native`, Cargo/Rust. |
| Output identity | `npm run check:identity` | Node.js, JS + native binaries, Cargo/Rust; asserts byte-identical emitted Rust. |
| `tast/` | `npm run test:tast` | TAST `purs` fork, Cargo/Rust, and sibling packages used by each fixture. |
| Pointer runtime | `npm run test:runtime` | Rust 1.85+; production sources and unit tests live in `runtime/perceus_ptr/` (Rc + Arc). |
| [`native/`](native/README.md) | `npm run test:native` | Fresh JS and native binaries, TAST fork, Spago, and Cargo. |
| Passing fixtures (`mu`) | `npm run test:passing -- --dev` | Autonomous sharded runner across all 309 active upstream passing fixtures (zero `purs`). |
| Library suites | `npm run test:libraries -- --verify-pins` | Autonomous sharded runner across all 57 pinned sibling `purust-*` library ports. |
| Release smoke | `npm run release:smoke` | Offline packaged tarball (`--package ... --native ...`) or direct binary (`--bin`) smoke test. |
| Release quality | `npm run release:quality` | Complete JSON-evidenced CI quality campaign (quick default, or `--full`). |
| Benchmark guard | `npm run check:bench-guard` | Built compiler, `altbak.pub`, `purust-*` libraries, C compiler, and Cargo/Rust. |
| [`integration/`](integration/README.md) | `npm run test:integration` | Prepared `b8x` environment; some checks require running Docker containers. |
| Passing fixtures (`purs`) | `./bin/test [fixture…]` | Sibling PureScript compiler tests, TAST `purs` fork, and `purust-*` packages. |
| Package modules | `./bin/modtest --help` | Sibling `purust-*` packages. |

`bin/test` stops on the first failure. Add `--keep-going` to collect failures
in `tests/runner/failures.txt`; `bin/test-audit.sh` invokes this mode.
`tests/runner/` is the working directory for those compiler fixture runs,
using the sibling `../purust-*` library ports via `--ffi-dir`.

The additional programs in `tests/runtime/` are manual integration probes for
`Aff` failure and concurrency behavior in the `b8x` Docker environment, distinct
from the `perceus_ptr` unit tests.

For focused checks, run a single script directly:

```bash
node --test tests/codegen/record-borrows.mjs
npm run test:passing -- --dev Fib.purs TCO.purs
npm run test:libraries -- --only prelude,effect,console --verify-pins
PURS=/path/to/tast/purs node tests/tast/type-instantiation.mjs
```

Tests preserve their temporary workspace on failure and print its path so you
can inspect generated Rust and command logs immediately.
