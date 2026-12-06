# Tests

Build the compiler hosts before running tests (`npm run build` for suites that
import `output/` or execute `bin/purust.js`, and `npm run build:native` for the
autonomous native binary embedding `mu`). Standalone applications compile
directly through embedded `mu` without `purs`; the `tast/` and `native/` suites
below also exercise the TAST `purs` fork. Run commands from the repository root.

| Suite | Command | Requirements |
| --- | --- | --- |
| `codegen/` | `npm test` or `npm run test:codegen` | Node.js, Rust, built JS modules and sibling `purust-*` FFI packages. |
| `tast/` | `npm run test:tast` | TAST `purs` fork, Cargo/Rust and the sibling packages used by each fixture. |
| Pointer runtime | `npm run test:runtime` | Rust; production sources and unit tests live in `runtime/perceus_ptr/`. |
| [`native/`](native/README.md) | `npm run test:native` | Fresh JS and native binaries, TAST fork, Spago and Cargo. |
| [`integration/`](integration/README.md) | `npm run test:integration` | Prepared b8x environment; some checks also require its running Docker containers. |
| Compiler passing fixtures | `./bin/test [fixture…]` | Sibling PureScript compiler tests and `purust-*` packages. |
| Package modules | `./bin/modtest --help` | Sibling `purust-*` packages. |

`bin/test` stops on the first failure. Add `--keep-going` to collect failures
in the ignored `tests/runner/failures.txt`; `bin/test-audit.sh` invokes this mode.
`tests/runner/` is the working directory for those compiler fixture runs.
The `tests/purust-*/` directories provide Rust FFI overrides for that suite.

The additional programs in `runtime/` exercise Aff failure and concurrency
behavior in the b8x Docker environment; they are manual integration probes.
They are distinct from the pointer runtime unit tests.

For focused checks, run a single script, for example:

```bash
node --test tests/codegen/record-borrows.mjs
PURS=/path/to/tast/purs node tests/tast/type-instantiation.mjs
```

Tests often keep a temporary workspace on failure and print its path. Inspect
the generated Rust and command logs there before changing compiler behavior.
