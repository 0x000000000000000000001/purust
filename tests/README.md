# Tests

Build the compiler host before running tests (`npm run build` for suites that
import `output/` or execute `bin/purust.js`, and `npm run build:native` for the
autonomous native binary embedding `mu`). Standalone applications compile
directly through embedded `mu` without `purs`; the `tast/` and `native/` suites
also exercise the TAST `purs` fork. Run all commands from the repository root.

| Suite | Command | Requirements |
| --- | --- | --- |
| Conventions | `npm run check:conventions` | Node.js; validates module layout, headers, and size baseline. |
| Docs & sync | `npm run check:docs` | Node.js; validates links, anchors, `package.json`, and `module-map.md`. |
| `codegen/` | `npm test` or `npm run test:codegen` | Node.js, Rust, built JS modules, and sibling `purust-*` FFI packages. |
| `cli.mjs` | `npm run test:cli` | Node.js, built `bin/purust.js`, Cargo/Rust. |
| `tast/` | `npm run test:tast` | TAST `purs` fork, Cargo/Rust, and sibling packages used by each fixture. |
| Pointer runtime | `npm run test:runtime` | Rust; production sources and unit tests live in `runtime/perceus_ptr/`. |
| [`native/`](native/README.md) | `npm run test:native` | Fresh JS and native binaries, TAST fork, Spago, and Cargo. |
| Release smoke | `npm run test:smoke` | Built `bin/purust.js` (or `--bin bin/purust-native`) and Cargo/Rust. |
| Benchmark guard | `npm run test:bench-guard` | Built compiler, `altbak.pub`, `purust-*` libraries, C compiler, and Cargo/Rust. |
| [`integration/`](integration/README.md) | `npm run test:integration` | Prepared `b8x` environment; some checks require running Docker containers. |
| Compiler passing fixtures | `./bin/test [fixture…]` | Sibling PureScript compiler tests and `purust-*` packages. |
| Package modules | `./bin/modtest --help` | Sibling `purust-*` packages. |

`bin/test` stops on the first failure. Add `--keep-going` to collect failures
in `tests/runner/failures.txt`; `bin/test-audit.sh` invokes this mode.
`tests/runner/` is the working directory for those compiler fixture runs, and
`tests/purust-*/` provides Rust FFI overrides for that suite.

The additional programs in `tests/runtime/` are manual integration probes for
`Aff` failure and concurrency behavior in the `b8x` Docker environment, distinct
from the `perceus_ptr` unit tests.

For focused checks, run a single script directly:

```bash
node --test tests/codegen/record-borrows.mjs
PURS=/path/to/tast/purs node tests/tast/type-instantiation.mjs
```

Tests preserve their temporary workspace on failure and print its path so you
can inspect generated Rust and command logs immediately.
