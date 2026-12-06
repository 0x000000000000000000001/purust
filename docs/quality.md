# Quality record

Dated qualification snapshot for `purust` (`edge`).

> [!NOTE]
> Every number in this record reflects real commands executed on the host noted
> below — no extrapolated or estimated figures.

## 2026-12-06 — Full qualification & 106-benchmark campaign

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: `/Users/0x1/.local/bin/purs` (local typed CoreFn fork)

### Compiler, runtime, and packaging suites

| Suite | Command | Result |
| --- | --- | --- |
| Upstream PureScript passing fixtures | `./bin/test` (native & JS hosts) | **356 / 356 (100%)** eligible passing fixtures |
| TAST fixtures | `PURS=/Users/0x1/.local/bin/purs npm run test:tast` | **40 / 40 (100%)** passing |
| Codegen & ownership suite (`Rc` + `Arc`) | `npm run test:codegen` | **94 / 94 (100%)** passing |
| Native vs JS emission parity & app smoke | `npm run test:native` | **312 / 312 (100%)** identical files across 152 fresh TAST modules |
| Ordered concurrent emission | `node tests/native/emission.mjs` | **Pass** |
| Perceus pointer runtime (`Rc` + `--features threaded` `Arc`) | `npm run test:runtime` | **Pass** (all single-threaded and threaded tests) |
| CLI contract (`init`, `-o`, `--dev`, `--watch`, `-q`, `--version`, ...) | `npm run test:cli` | **Pass** |
| Launcher fallback (`purust` -> `purust.js`) | `npm run test:launcher` | **Pass** |
| Embedded runtime synchronization (`.js` / `.rs` / `.go`) | `npm run test:embed` | **Pass** |
| Documentation & link checker | `npm run check:docs` | **Pass** (0 broken links, 0 missing docs) |
| Package surface & tarball check | `npm run test:package` | **Pass** |
| Bootstrap manifest checksums | `npm run checksums` | **Pass** |
| Runnable examples | `examples/hello-world`, `examples/hello-ffi`, `examples/ffi-session/run.mjs` | **Pass** |

### Sibling Rust library ecosystem (`./bin/modtest`)

- **53 / 54** Rust-ported `purust-*` libraries pass their complete PureScript + Rust test suites (`PURS=/Users/0x1/.local/bin/purs ./bin/modtest`).
- **Known remaining gaps (2 of 55 sibling repos)**:
  - `purust-yoga-json`: **60 / 61** passing; the single remaining test (`roundtrips Either`) is a JSON object key serialization ordering difference (`{"type":"right","value":3}` vs `{"value":3,"type":"right"}`) from `Record.Builder` insertion order vs record struct field order.
  - `purust-argonaut-core`: `bin/test` still points to the legacy `gopurs` test runner and has not been switched to `purust` yet.

### `altbak.pub` 106-benchmark validated runtime campaign

Protocol: frozen release builds, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `altbak.pub/docs/benchmark-results/2026-12-06-rust-106-benchmarks.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (`≤ 1.50×` /C, `≤ 1.20×` /Go) | 8 | **13.61 ms** | **`0.94×`** (`14.42 ms`) | **`0.082×`** (`166.10 ms`) | — |
| **WIP** | 98 | **23.35 ms** | `2.62×` (`8.91 ms`) | **`0.28×`** (`84.53 ms`) | — |
| **Total** | **106 / 106** | **36.96 ms** | **`1.58×`** (`23.33 ms`) | **`0.15×`** (`250.63 ms`) | **`0.22×`** (`166.18 ms`) |

- **`Stable` benchmarks (8)**: `Fibonacci` (`0.12 μs`), `Ackermann` (`16.93 μs`), `Red-Black Tree` (`1441.39 μs`), `pure/mutual-rec-1000` (`35.51 μs`), `number/math-chain-10000` (`36.53 μs`), `array/sortWith-records-2000` (`38.71 μs`), `int/bits-hash-10000` (`96.05 μs`), `JSON to Typed AST` (`11947.54 μs`) — `Q₄/C = 1.50×`, `G/C = 0.95×`.
- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.38×`** (**2.63× faster** than `purs` JS in geometric mean) and **`Q₂/JS = 0.56×`** (**1.79× faster** than `purs` JS at the median).
- **Progress over the campaign**:
  - Full 106-benchmark total dropped from **`77.23 ms`** (pass 1) to **`36.96 ms`** (**2.09× speedup**), with `AppAll` (103 in-process benchmarks) dropping from **`108.37 ms`** initial unblocked baseline to **`49.92 ms`** (pass 1) to **`15.29 ms`** (**7.09× cumulative speedup**), and `JSON to Typed AST` improving from **`17.84 ms`** to **`11.95 ms`** (`1.49×`, faster than `gopurs` at `12.69 ms`).
