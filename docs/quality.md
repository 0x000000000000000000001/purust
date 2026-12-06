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

| Section | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Core stresstest | 14 | **1.84 ms** | **`0.50×`** (`3.67 ms`) | **`0.016×`** (`111.88 ms`) | **`0.028×`** (`66.89 ms`) |
| Library suite (`AppAll`) | 89 | **13.44 ms** | — | — | — |
| `AppAll` combined (`Core + Library`) | 103 | **15.29 ms** | — | **`0.11×`** (`135.40 ms`) | **`0.18×`** (`83.64 ms`) |
| `Array Indexing` (8.39M boxed reads, N=16384) | 1 | **8.64 ms** (`1.030 ns/read`, `0.0 B/read`) | `1.31×` (`6.59 ms`) | **`0.34×`** (`25.30 ms`) | `0.66×` (`13.03 ms`) |
| `JSON to Typed AST` (combined parse + decode) | 1 | **11.95 ms** | `1.13×` (`10.56 ms`) | **`0.15×`** (`80.65 ms`) | **`0.19×`** (`63.27 ms`) |
| `JSON Decoding` (combined parse + decode) | 1 | **1.09 ms** | `1.65×` (`0.66 ms`) | **`0.12×`** (`9.28 ms`) | **`0.17×`** (`6.25 ms`) |
| **Grand Total** | **106 / 106** | **36.96 ms** | **`1.58×`** (`23.33 ms`) | **`0.15×`** (`250.63 ms`) | **`0.22×`** (`166.18 ms`) |

- **Maturity split (`#### Rust` table, mirroring `#### Go`)**: **`8 Stable`** (`13.61 ms`, **`0.94×`** vs C `-O3`, `Q₄/C = 1.50×`, `G/C = 0.95×` — benchmarks at the general optimization floor: `Fibonacci`, `Ackermann`, `Red-Black Tree`, `pure/mutual-rec-1000`, `number/math-chain-10000`, `array/sortWith-records-2000`, `int/bits-hash-10000`, `JSON to Typed AST`) and **`98 WIP`** (`23.35 ms`, `2.62×` vs C `-O3`, `0.28×` vs `purs` JS).
- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.38×`** (**2.63× faster** than `purs` JS in geometric mean) and **`Q₂/JS = 0.56×`** (**1.79× faster** than `purs` JS at the median).
- **Progress over the campaign**:
  - `AppAll` (103 cases) dropped from **`108.37 ms`** initial unblocked baseline to **`49.92 ms`** (pass 1) to **`15.29 ms`** (**7.09× cumulative speedup**; **3.27×** over pass 1).
  - Full 106-benchmark total dropped from **`77.23 ms`** (pass 1) to **`36.96 ms`** (**2.09× speedup**), with `JSON to Typed AST` improving from **`17.84 ms`** to **`11.95 ms`** (`1.49×`, faster than `gopurs` at `12.69 ms`).
