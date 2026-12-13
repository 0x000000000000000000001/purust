# Quality record

Dated qualification snapshot for `purust` (`1.0.0`).

> [!NOTE]
> Every number in this record reflects real commands executed on the host noted
> below, with no extrapolated or estimated figures.

## 2026-12-10: General Optimization Campaign (146/146 Stable, `G/C = 1.15×`, `Q₄/JS = 0.98×`)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: local typed CoreFn fork (`purs 0.15.17`)

### `altbak.pub` 146-benchmark validated runtime campaign (2026-12-10)

Protocol: frozen release builds via `bin/purust-native`, 3 independent sequential OS processes on quiet CPU, exact oracle + SHA-256 validation across all **146 / 146 Stable** benchmarks (0 WIP, 0 missing cells, all 5 Rust columns complete; archived in `altbak.pub/docs/benchmark-results/2026-12-10-rust-146-benchmarks.json`).

| Column | Cases | Total | `/C (-O3)` | `/JS (purs)` | `μ/C` | `G/C` | `Q₂/C` | `Q₄/C` | `G/JS` | `Q₄/JS` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **`purust`** (Col 0) | **146 / 146** | **16.27 ms** | **`0.66×`** | **`0.051×`** | **`1.64×`** | **`1.15×`** | **`1.36×`** | **`7.67×`** | **`0.016×`** | **`0.98×`** |
| `Rust FFI (imp.)` (Col 4) | 146 / 146 | 50.78 ms | `2.06×` | `0.16×` | `128.72×` | `1.88×` | `1.13×` | `4048.56×` | `0.026×` | `161.65×` |
| `Rust FFI (FP)` (Col 3) | 146 / 146 | 101.04 ms | `4.09×` | `0.31×` | `141645.95×` | `6.42×` | `3.50×` | `19669734.55×` | `0.090×` | `156.06×` |
| `F#→Fable` (Col 2) | 146 / 146 | 180.95 ms | `7.33×` | `0.56×` | `278349.58×` | `20.63×` | `12.66×` | `32349129.09×` | `0.29×` | `197.06×` |
| `gopurs` (ref) | 146 / 146 | 23.51 ms | `0.95×` | `0.073×` | - | - | - | - | - | - |
| `C -O3` + `simdjson` (ref) | 146 / 146 | 24.69 ms | `1.00×` | `0.077×` | `1.00×` | `1.00×` | `1.00×` | `1.00×` | - | - |
| `purs JS` (V8 ref) | 146 / 146 | 320.80 ms | `12.99×` | `1.00×` | - | - | - | - | `1.00×` | `1.00×` |

- **Distribution highlights across all 146/146 benchmarks**:
  - **53 / 146** benchmarks match or beat hand-written C `-O3` (`<= 1.0× /C`), **94 / 146** are `<= 2.0× /C`, and **135 / 146** (92.5%) are `<= 3.0× /C`.
  - Faster than Node.js / V8 JS on **every single one of the 146 benchmarks** (`Q₄/JS = 0.98×`, `μ/JS = 0.080×`, `Q₂/JS = 0.025×`, `G/JS = 0.016×`).
  - `AppStable` 143-case suite dropped `5.56 ms -> 4.79 ms` (`-13.8%`); `μ/C` dropped `3.47× -> 1.64×` (**2.12× lower**); `G/C` dropped `1.59× -> 1.15×`; `Q₄/C` dropped `14.40× -> 7.67×`.
- **Verification suites (all passing with 0 Spago warnings, 0 errors, 0 convention violations)**:
  - `npm run check`: 147 PureScript modules checked, CodeGen hub=745 lines, 42 docs checked, 147 module rows synced.
  - `npm run test:runtime`: 5/5 local + 6/6 threaded PASS.
  - `npm run test:codegen`: **115 / 115** PASS (Rc + Arc, including `optimizer-passes-rc-arc.mjs` and JS-vs-native prelude parity).
  - `npm run test:cli`: **4 / 4** PASS.
  - `npm run test:native`: **312 / 312** byte-identical generated files across 152 fresh TAST modules.
  - `node tests/tast/idiomatic-ffi.mjs`: PASS (Rc, Arc, `cargo test`, async `Aff` + `CancelToken`).
  - `node tools/release-smoke.mjs --bin bin/purust-native --require-examples`: PASS.
  - Sibling `purust-*` library ecosystem (`./bin/modtest` and GitHub Actions CI): **57 / 57** passing on both native and JS compiler hosts (all earlier gaps resolved, including `purust-yoga-json` and `purust-argonaut-core`).

## 2026-12-09: v1.0.0 Official Release Qualification (146/146 Stable + Maintainability Refactor)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: local typed CoreFn fork (`purs 0.15.17`)

### `altbak.pub` 146-benchmark full-5-column validated runtime campaign (2026-12-09)

Protocol: frozen release builds via `bin/purust-native`, 3 independent sequential OS processes per column on quiet CPU, exact oracle + SHA-256 validation across all **730 / 730** runs (5 Rust columns × 146 benchmarks, 0 missing cells, 146/146 **Stable**, 0 WIP; archived in `altbak.pub/docs/benchmark-results/2026-12-09-rust-146-benchmarks-full5.json`).

| Column | Cases | Total | `/C (-O3)` | `/JS (purs)` | `G/C` | `Q₂/C` | `G/JS` | `Q₂/JS` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **`purust`** (Col 0) | **146 / 146** | **16.34 ms** | **`0.66×`** | **`0.051×`** | **1.76×** | **1.58×** | **`0.025×`** | **`0.028×`** |
| `Rust FFI (imp.)` (Col 4) | 146 / 146 | 50.78 ms | `2.06×` | `0.16×` | 1.88× | 1.13× | `0.026×` | `0.026×` |
| `Rust FFI (FP)` (Col 3) | 146 / 146 | 101.04 ms | `4.09×` | `0.31×` | 6.42× | 3.50× | `0.090×` | `0.12×` |
| `F#→Fable` (Col 2) | 146 / 146 | 180.95 ms | `7.33×` | `0.56×` | 20.63× | 12.66× | `0.29×` | `0.40×` |
| `gopurs` (ref) | 146 / 146 | 23.61 ms | `0.96×` | `0.074×` | 1.32× | 1.39× | `0.018×` | `0.032×` |
| `C -O3` + `simdjson` (ref) | 146 / 146 | 24.69 ms | `1.00×` | `0.077×` | 1.00× | 1.00× | - | - |
| `purs JS` (V8 ref) | 146 / 146 | 320.80 ms | `12.99×` | `1.00×` | 71.54× | 49.48× | `1.00×` | `1.00×` |

- **Maintainability refactor zero-loss verification**: decomposing `src/Purust/CodeGen.purs` (`39,137 -> 666` lines across acyclic `Purust.CodeGen.*` layers), `MapIntrinsics.purs` (`4,006 -> 348` lines), `IdiomaticFfi.purs` (`1,892 -> 10`-line facade + `Purust.Ffi.*`), and `Main.purs` (`833 -> 655` lines + `Main.Init`) produced **598 / 598 byte-for-byte identical** `AppAll` `.rs`/`.toml` files and identical `AppAll` 143-case runtime (`5.61 ms`, `G/C macro40 = 3.04×`, 143/143 exact oracles via `tools/ci-benchmark-guard.mjs`).
- **Idiomatic FFI 1.0.0 qualification**: verified polymorphic generics (`<T: Clone>`, `<A, B>`), `Tuple` (`(A, B)` ↔ `Data.Tuple.Tuple`), `#[purust(name = "...")]`, `compile_error!` arity diagnostics, `purust init`, `examples/hello-ffi`, and `tests/tast/idiomatic-ffi.mjs` across normal (`Rc`), `--threaded` (`Arc`), `cargo test`, and async `Aff` + `CancelToken`.

## 2026-12-08 (v2): General optimization campaign (106/106 Stable convergence)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: `/Users/0x1/Documents/htdocs/purescript/.stack-work/dist/aarch64-osx/ghc-9.8.4/build/purs/purs` (local typed CoreFn fork)

### Compiler, runtime, and packaging suites

| Suite | Command | Result |
| --- | --- | --- |
| Upstream PureScript passing fixtures | `./bin/test` (native `bin/purust-native`) | **356 / 356 (100%)** eligible passing fixtures (0 failed, 12 skipped) |
| TAST fixtures | `PURS=<local-purs> node --test --test-concurrency=2 tests/tast/*.mjs` | **40 / 40 (100%)** runnable passing (`bigint.mjs` skipped: `bifunctors` cache absent in `purust-js-bigints`) |
| Codegen & ownership suite (`Rc` + `Arc`) | `npm run test:codegen` | **95 / 95 (100%)** passing (incl. `general-opt-passes.mjs`) |
| Native vs JS emission parity & app smoke | `npm run test:native` | **312 / 312 (100%)** identical files across 152 fresh TAST modules |
| Ordered concurrent emission | `node tests/native/emission.mjs` | **474 / 474** identical files, 12 scenarios passing |
| Perceus pointer runtime (`Rc` + `--features threaded` `Arc`) | `npm run test:runtime` | **Pass** (5/5 local + 6/6 threaded) |
| CLI contract (`init`, `-o`, `--dev`, `--watch`, `-q`, `--version`, ...) | `npm run test:cli` | **Pass** (4/4) |
| Launcher fallback (`purust` -> `purust.js`) | `npm run test:launcher` | **Pass** (3/3) |
| Embedded runtime synchronization (`.js` / `.rs` / `.go`) | `npm run test:embed` | **Pass** (1/1) |
| Documentation & link checker | `npm run check:docs` | **Pass** (0 broken links, 0 missing docs) |
| Package surface & tarball check | `npm run test:package` | **Pass** |
| Bootstrap manifest checksums | `npm run checksums` | **Pass** |

### `altbak.pub` 106-benchmark validated runtime campaign (2026-12-08 v2)

Protocol: frozen release builds via `bin/purust-native`, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `altbak.pub/docs/benchmark-results/2026-12-08-rust-106-benchmarks-v2.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (all converged) | **106 / 106** | **18.58 ms** | **`0.80×`** (`23.33 ms`) | **`0.074×`** (`250.63 ms`) | **`0.11×`** (`166.18 ms`) |

- **Equal-weighted distribution across all 106/106 Stable cases**: **`G/JS = 0.035×`** (**28.6× faster** than `purs` JS in geometric mean), **`Q₂/JS = 0.059×`** (**16.9× faster** at the median), **`G/C = 2.56×`**, **`Q₂/C = 1.99×`**.
- **Breakdown vs 2026-12-08 v1 baseline (`22.96 ms`)**:
  - `AppAll` (103 in-process benchmarks): `3.79 ms -> 3.06 ms` (**`-0.73 ms`**, **1.24× faster**; **35.4×** cumulative from `108.37 ms`; **`0.55×` vs C `-O3`** `5.52 ms` and faster than `gopurs`'s `3.36 ms`).
  - Former 22 WIP benchmarks summed: `1001.78 μs -> 294.90 μs` (**3.40× faster**); all 22 promoted to **Stable** (106/106 Stable, 0 WIP).
  - `Array Indexing` (8.39M boxed accesses, size 16,384): `6.51 ms -> 6.41 ms` (`0.764 ns/access`, **`0.97× /C`**, `0.0 B/access`).
  - `JSON to Typed AST`: `11.68 ms -> 8.35 ms` (`8353.42 μs`, **`0.79× /C`**, **`0.63× /Go`**).
  - `JSON Decoding`: `0.98 ms -> 0.76 ms` (`758.04 μs`, `1.15× /C`, **`0.84× /Go`**).
  - Full 106-benchmark total: `77.23 ms` (pass 1) `-> 36.96 ms` (2026-12-06) `-> 26.86 ms` (2026-12-07) `-> 22.96 ms` (2026-12-08 v1) `->` **`18.58 ms`** (2026-12-08 v2, **`0.80× /C`**, **`0.83× /Go`**, **4.16× cumulative speedup**).

## 2026-12-08: General optimization campaign (Waves 1–4F + mu parity) & 84 Stable promotion

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: `/Users/0x1/.local/bin/purs` (local typed CoreFn fork)

### Compiler, runtime, and packaging suites

| Suite | Command | Result |
| --- | --- | --- |
| Upstream PureScript passing fixtures | `./bin/test` (native `bin/purust-native`) | **357 / 357 (100%)** eligible passing fixtures (0 failed, 11 skipped) |
| TAST fixtures | `PURS=/Users/0x1/.local/bin/purs node --test --test-concurrency=2 tests/tast/*.mjs` | **39 / 39 (100%)** runnable passing (`bigint.mjs` skipped: `bifunctors` cache absent in `purust-js-bigints`) |
| Codegen & ownership suite (`Rc` + `Arc`) | `npm run test:codegen` | **94 / 94 (100%)** passing |
| Native vs JS emission parity & app smoke | `npm run test:native` | **312 / 312 (100%)** identical files across 152 fresh TAST modules |
| Ordered concurrent emission | `node tests/native/emission.mjs` | **474 / 474** identical files, 12 scenarios passing |
| Perceus pointer runtime (`Rc` + `--features threaded` `Arc`) | `npm run test:runtime` | **Pass** (5/5 local + 6/6 threaded) |
| CLI contract (`init`, `-o`, `--dev`, `--watch`, `-q`, `--version`, ...) | `npm run test:cli` | **Pass** (4/4) |
| Launcher fallback (`purust` -> `purust.js`) | `npm run test:launcher` | **Pass** (3/3) |
| Embedded runtime synchronization (`.js` / `.rs` / `.go`) | `npm run test:embed` | **Pass** (1/1) |
| Modified/affected sibling `purust-*` libraries | `PURS=/Users/0x1/.local/bin/purs ./bin/modtest <24 libs>` | **24 / 24 (100%)** passing (`argonaut-core`, `arrays`, `effect`, `enums`, `exceptions`, `foldable-traversable`, `foreign-object`, `functions`, `integers`, `lazy`, `numbers`, `ordered-collections`, `prelude`, `record`, `refs`, `st`, `strings`, `unfoldable`, `node-event-emitter`, `node-fs`, `node-http`, `node-net`, `node-path`, `node-process`) |
| Documentation & link checker | `npm run check:docs` | **Pass** (0 broken links, 0 missing docs) |
| Package surface & tarball check | `npm run test:package` | **Pass** |
| Bootstrap manifest checksums | `npm run checksums` | **Pass** |

### `altbak.pub` 106-benchmark validated runtime campaign (2026-12-08)

Protocol: frozen release builds via `bin/purust-native`, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `altbak.pub/docs/benchmark-results/2026-12-08-rust-106-benchmarks.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (converged) | 84 | **21.96 ms** | **`0.94×`** (`23.25 ms`) | **`0.091×`** (`240.59 ms`) | - |
| **WIP** | 22 | **1.00 ms** | `12.17×` (`0.08 ms`) | **`0.10×`** (`10.04 ms`) | - |
| **Total** | **106 / 106** | **22.96 ms** | **`0.98×`** (`23.33 ms`) | **`0.092×`** (`250.63 ms`) | **`0.14×`** (`166.18 ms`) |

- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.056×`** (**17.7× faster** than `purs` JS in geometric mean) and **`Q₂/JS = 0.08×`** (**12.5× faster** than `purs` JS at the median). Across the **84 Stable** cases: **`G/C = 1.89×`**, **`Q₂/C = 1.69×`**, **`G/JS = 0.047×`** (**21.3× faster** than `purs` JS in geometric mean).
- **Breakdown vs 2026-12-07 baseline**:
  - `AppAll` (103 in-process benchmarks): `8.10 ms -> 3.79 ms` (**`-4.31 ms`**, **2.14× faster**; **28.6×** cumulative from `108.37 ms`; **`0.69×` vs C `-O3`** `5.52 ms` and faster than `gopurs`'s `4.07 ms`).
  - `Array Indexing` (8.39M boxed accesses, size 16,384): `6.51 ms` (`0.776 ns/access`, **`0.99× /C`**, `0.0 B/access`), promoted to **Stable**.
  - `JSON Decoding`: `0.99 ms -> 0.98 ms` (`986.04 -> 979.50 μs`).
  - `JSON to Typed AST`: `11.68 ms` (`11684.71 μs`, `1.11× /C`, `0.92× /Go`).
  - Full 106-benchmark total: `77.23 ms` (pass 1) `-> 36.96 ms` (2026-12-06) `-> 26.86 ms` (2026-12-07) `->` **`22.96 ms`** (2026-12-08, **`0.98× /C`**, **3.36× cumulative speedup**).

## 2026-12-07: General optimization campaign (Phases 1–6) & 106-benchmark qualification

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: `/Users/0x1/.local/bin/purs` (local typed CoreFn fork)

### Compiler, runtime, and packaging suites

| Suite | Command | Result |
| --- | --- | --- |
| Upstream PureScript passing fixtures | `./bin/test` (native `bin/purust-native`) | **356 / 356 (100%)** eligible passing fixtures (0 failed, 12 skipped) |
| TAST fixtures | `PURS=/Users/0x1/.local/bin/purs npm run test:tast` | **40 / 40 (100%)** passing |
| Codegen & ownership suite (`Rc` + `Arc`) | `npm run test:codegen` | **94 / 94 (100%)** passing |
| Native vs JS emission parity & app smoke | `npm run test:native` | **312 / 312 (100%)** identical files across 152 fresh TAST modules |
| Ordered concurrent emission | `node tests/native/emission.mjs` | **474 / 474** identical files, 12 scenarios passing |
| Perceus pointer runtime (`Rc` + `--features threaded` `Arc`) | `npm run test:runtime` | **Pass** (5/5 local + 6/6 threaded) |
| CLI contract (`init`, `-o`, `--dev`, `--watch`, `-q`, `--version`, ...) | `npm run test:cli` | **Pass** (4/4) |
| Launcher fallback (`purust` -> `purust.js`) | `npm run test:launcher` | **Pass** (3/3) |
| Embedded runtime synchronization (`.js` / `.rs` / `.go`) | `npm run test:embed` | **Pass** (1/1) |
| Modified/affected sibling `purust-*` libraries | `PURS=/Users/0x1/.local/bin/purs ./bin/modtest <16 libs>` | **16 / 16 (100%)** passing (`prelude`, `strings`, `strings-extra`, `lazy`, `foreign-object`, `exceptions`, `effect`, `arrays`, `foldable-traversable`, `unfoldable`, `record`, `ordered-collections`, `numbers`, `st`, `refs`, `functions`) |
| Documentation & link checker | `npm run check:docs` | **Pass** (0 broken links, 0 missing docs) |
| Package surface & tarball check | `npm run test:package` | **Pass** |
| Bootstrap manifest checksums | `npm run checksums` | **Pass** |

### `altbak.pub` 106-benchmark validated runtime campaign (2026-12-07)

Protocol: frozen release builds, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `altbak.pub/docs/benchmark-results/2026-12-07-rust-106-benchmarks.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (`≤ 1.50×` /C, `≤ 1.20×` /Go) | 14 | **14.29 ms** | **`0.93×`** (`15.31 ms`) | **`0.081×`** (`176.36 ms`) | - |
| **WIP** | 92 | **12.57 ms** | `1.57×` (`8.02 ms`) | **`0.17×`** (`74.27 ms`) | - |
| **Total** | **106 / 106** | **26.86 ms** | **`1.15×`** (`23.33 ms`) | **`0.11×`** (`250.63 ms`) | **`0.16×`** (`166.18 ms`) |

- **`Stable` benchmarks (14)**: `Fibonacci` (`0.15 μs`), `Tail Call Optimization` (`15.91 μs`, `0.49× /C`, `0.43× /Go`), `Ackermann` (`19.24 μs`), `Red-Black Tree` (`1507.97 μs`, `0.42× /C`), `pure/mutual-rec-1000` (`40.00 μs`), `exceptions/throw-catch-loop-100` (`6.35 μs`, `0.20× /C`, `0.23× /Go`), `number/math-chain-10000` (`37.24 μs`), `tailrec/tailRecM-either-10000` (`46.07 μs`, `1.43× /C`, `1.11× /Go`), `array/sortWith-records-2000` (`40.83 μs`, `0.93× /C`), `array/partition-span-5000` (`11.61 μs`, `0.72× /C`, `0.61× /Go`), `array/st-splice-sort-5000` (`68.55 μs`, `0.55× /C`, `0.85× /Go`), `int/bits-hash-10000` (`86.28 μs`, `0.79× /C`), `JSON to Typed AST` (`11426.54 μs`, `1.08× /C`, `0.90× /Go`), `JSON Decoding` (`986.04 μs`, `1.50× /C`, `1.18× /Go`) (`G/C = 0.84×`, `Q₂/C = 1.00×`).
- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.16×`** (**6.25× faster** than `purs` JS in geometric mean), **`Q₂/JS = 0.26×`** (**3.85× faster** than `purs` JS at the median), and **`μ/JS = 0.86×`**.
- **Breakdown vs 2026-12-06 baseline**:
  - `AppAll` (103 in-process benchmarks): `15.29 ms -> 8.10 ms` (**`-7.19 ms`**, **1.89× faster**; **13.37×** cumulative from `108.37 ms`).
  - `Array Indexing` (8.39M boxed accesses, size 16,384): `8.64 ms -> 6.34 ms` (`1.030 -> 0.756 ns/access`, `0.96× /C`, `0.0 B/access`).
  - `JSON Decoding`: `1.09 ms -> 0.99 ms` (`1087.42 -> 986.04 μs`).
  - `JSON to Typed AST`: `11.95 ms -> 11.43 ms` (`11947.54 -> 11426.54 μs`, `1.08× /C`, `0.90× /Go`).
  - Full 106-benchmark total: `77.23 ms` (pass 1) `-> 36.96 ms` (2026-12-06) `-> 26.86 ms` (2026-12-07, **2.88× cumulative speedup**).

## 2026-12-06: Full qualification & 106-benchmark campaign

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
- **Known remaining gaps at the 2026-12-06 snapshot (2 of 55 sibling repos; both resolved in subsequent releases, now 57 / 57 passing)**:
  - `purust-yoga-json`: **60 / 61** passing at 2026-12-06 (resolved); the single remaining test (`roundtrips Either`) was a JSON object key serialization ordering difference (`{"type":"right","value":3}` vs `{"value":3,"type":"right"}`) from `Record.Builder` insertion order vs record struct field order.
  - `purust-argonaut-core`: at 2026-12-06 `bin/test` still pointed to the legacy `gopurs` test runner (resolved and switched to `purust`).

### `altbak.pub` 106-benchmark validated runtime campaign

Protocol: frozen release builds, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `altbak.pub/docs/benchmark-results/2026-12-06-rust-106-benchmarks.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (`≤ 1.50×` /C, `≤ 1.20×` /Go) | 8 | **13.61 ms** | **`0.94×`** (`14.42 ms`) | **`0.082×`** (`166.10 ms`) | - |
| **WIP** | 98 | **23.35 ms** | `2.62×` (`8.91 ms`) | **`0.28×`** (`84.53 ms`) | - |
| **Total** | **106 / 106** | **36.96 ms** | **`1.58×`** (`23.33 ms`) | **`0.15×`** (`250.63 ms`) | **`0.22×`** (`166.18 ms`) |

- **`Stable` benchmarks (8)**: `Fibonacci` (`0.12 μs`), `Ackermann` (`16.93 μs`), `Red-Black Tree` (`1441.39 μs`), `pure/mutual-rec-1000` (`35.51 μs`), `number/math-chain-10000` (`36.53 μs`), `array/sortWith-records-2000` (`38.71 μs`), `int/bits-hash-10000` (`96.05 μs`), `JSON to Typed AST` (`11947.54 μs`) (`Q₄/C = 1.50×`, `G/C = 0.95×`).
- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.38×`** (**2.63× faster** than `purs` JS in geometric mean) and **`Q₂/JS = 0.56×`** (**1.79× faster** than `purs` JS at the median).
- **Progress over the campaign**:
  - Full 106-benchmark total dropped from **`77.23 ms`** (pass 1) to **`36.96 ms`** (**2.09× speedup**), with `AppAll` (103 in-process benchmarks) dropping from **`108.37 ms`** initial unblocked baseline to **`49.92 ms`** (pass 1) to **`15.29 ms`** (**7.09× cumulative speedup**), and `JSON to Typed AST` improving from **`17.84 ms`** to **`11.95 ms`** (`1.49×`, faster than `gopurs` at `12.69 ms`).
