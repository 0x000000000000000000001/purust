# Quality record

Dated qualification snapshot for `purust` (`edge`).

> [!NOTE]
> Every number in this record reflects real commands executed on the host noted
> below — no extrapolated or estimated figures.

## 2026-12-06 — Full qualification & 106-benchmark campaign

- **Platform**: macOS arm64 (Apple M4 Pro, 12 physical CPUs)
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
| Core stresstest | 14 | **8.59 ms** | `2.34×` (`3.67 ms`) | **`0.077×`** (`111.88 ms`) | `0.13×` (`66.89 ms`) |
| Library suite (`AppAll` WIP) | 89 | **41.33 ms** | — | — | — |
| `AppAll` combined (`Core + Library`) | 103 | **49.92 ms** | — | **`0.37×`** (`135.40 ms`) | **`0.60×`** (`83.64 ms`) |
| `Array Indexing` (8.39M boxed reads, N=16384) | 1 | **8.36 ms** (`0.996 ns/read`) | `1.27×` (`6.59 ms`) | **`0.33×`** (`25.30 ms`) | `0.64×` (`13.03 ms`) |
| `JSON to Typed AST` (combined parse + decode) | 1 | **17.84 ms** | `1.69×` (`10.56 ms`) | **`0.22×`** (`80.65 ms`) | `0.28×` (`63.27 ms`) |
| `JSON Decoding` (combined parse + decode) | 1 | **1.13 ms** | `1.72×` (`0.66 ms`) | **`0.12×`** (`9.28 ms`) | `0.18×` (`6.25 ms`) |
| **Grand Total** | **106 / 106** | **77.23 ms** | **`3.31×`** (`23.33 ms`) | **`0.31×`** (`250.63 ms`) | **`0.46×`** (`166.18 ms`) |

- **Equal-weighted geometric mean across all 106 cases**: **`G/JS = 0.93×`** (faster than `purs` JS even in equal-weighted geometric mean), `Q₂/JS = 1.42×`.
- **Progress over the campaign**: `AppAll` (103 cases) dropped from **`108.37 ms`** initial unblocked baseline to **`49.92 ms`** (**2.17× speedup**).
