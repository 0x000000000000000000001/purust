# Quality record

Dated qualification snapshot for `purust` (`1.5.0`).

> [!NOTE]
> Every number in this record reflects real commands executed on the host noted
> below, with no extrapolated or estimated figures.

## 2026-12-29: v1.5.0 Release Qualification (Array/String/STArray Codegen Generalizations, AutoPar Lifted-Fn Capture Fix, Single-Threaded Workspace Hygiene, `purust-*` Ecosystem Updates)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchains**: stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`) + nightly Miri (`miri 0.1.0 (969b803cbe 2026-08-09)`, Stacked Borrows, Tree Borrows, `-Zmiri-strict-provenance`, leak and data-race checks)
- **Node.js**: `v24.8.0` (V8)

### Key empirical measurements and regression suites verified for `v1.5.0`

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Self-hosted Rust fixed point | `tools/build-native.sh --self-host` (698 modules) | **Pass** (**916 / 916** byte-identical `.rs` and `Cargo.toml` files; `257 MB` binary, `44.1 s` Stage 2 emit) |
| Full Miri soundness suite (`perceus_ptr`, generated core `Rc`/`Arc`, real `purust-*` FFI `Rc`/`Arc`) | `npm run test:miri -- --require-libs` (Stacked Borrows + Tree Borrows + `-Zmiri-strict-provenance` + leak + data-race checks) | **Pass** (**12 / 12** suites, 0 UB, 0 provenance violations, 0 leaks, 0 data races) |
| `perceus_ptr` pointer runtime | `npm run test:runtime` (local + `--features threaded`) | **Pass** (29/29 local + 29/29 threaded) |
| Codegen, FFI & multi-type optimization suites | `npm run test:codegen` (incl. `auto-par-partial-local-fn`, `bytes-ffi`, `str-btree-map`, `starray-stcell-and-private-workers`) | **Pass** (**361 / 361** in Rc + Arc) |
| TAST end-to-end suite | `npm run test:tast` (incl. `bigint`, `derived-eq`, `foreign-error`, `value-enums-interop`, `grouped-workspace`, `idiomatic-ffi`) | **Pass** (**47 / 47** in Rc + Arc) |
| CLI, daemon, native smoke & host identity | `npm run test:cli && npm run test:daemon && npm run test:native && npm run check:identity -- --require-examples` | **Pass** (6/6 CLI, 7/7 daemon, 152 modules / 312 identical files native smoke, 7/7 JS vs native byte-for-byte identity + warm mtime preserved) |
| Upstream passing fixtures (embedded `mu`) | `npm run test:passing -- --dev --jobs 4` | **Pass** (**309 / 309** passed, 0 failed, 59 skipped) |
| Sibling `purust-*` library ecosystem | `npm run test:libraries` + `node tools/ci/fetch-bootstrap.mjs --verify-libs ..` | **Pass** (**57 / 57** library suites passed, 0 failed; 57/57 pinned SHAs verified) |
| Packaging, CI tools, embed, launcher, install & Nix flake | `npm run check && npm run test:package && npm run test:ci-tools && npm run test:embed && npm run test:launcher && npm run test:install` + `nix flake show --all-systems --no-update-lock-file` | **Pass** (384 modules, CodeGen hub=734 lines, 46 docs, 30 packaged files, 27/27 CI tools, 1/1 embed, 4/4 launcher, 3/3 install, 3 Nix platforms) |
| `polypurs` CI benchmark & runtime guardrail | `npm run check:bench-guard -- --skip-dev-run` (`AppWip`, 150 cases) | **Pass** (305 modules, `1936 ms` cold compile, `12838.6 KiB` emitted Rust, **150 / 150** exact oracles, `5.58 ms` runtime, `G(purust/C -O3) = 1.6276x`) |

## 2026-12-28: v1.4.0 Release Qualification (`StrBTree` CoW String Maps, Miri CI Soundness, Cross-Module Typeclass Monomorphization, `ST`/`Map.alter`/Staged Closure Generalizations)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchains**: stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`) + nightly Miri (`miri 0.1.0 (969b803cbe 2026-08-09)`, Stacked Borrows, Tree Borrows, `-Zmiri-strict-provenance`, leak and data-race checks)
- **Node.js**: `v24.8.0` (V8)

### Key empirical measurements and regression suites verified for `v1.4.0`

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Self-hosted Rust fixed point | `PURUST_SEED_BIN=/nonexistent tools/build-native.sh --self-host` (668 modules) | **Pass** (**850 / 850** byte-identical `.rs` and `Cargo.toml` files; `202 MB` binary, `43.0 s` Stage 2 emit) |
| Full Miri soundness suite (`perceus_ptr`, generated core `Rc`/`Arc`, real `purust-*` FFI `Rc`/`Arc`) | `npm run test:miri -- --require-libs` (Stacked Borrows + Tree Borrows + `-Zmiri-strict-provenance` + leak + data-race checks) | **Pass** (**12 / 12** suites, 0 UB, 0 provenance violations, 0 leaks, 0 data races; wired into `.github/workflows/ci.yml`) |
| `perceus_ptr` pointer runtime | `npm run test:runtime` (local + `--features threaded`) | **Pass** (13/13 local + 22/22 threaded) |
| Codegen, FFI & multi-type optimization suites | `npm run test:codegen` (incl. `str-btree-map`, `staged-map-alter-st-and-cross-mono`, `floated-fusion-and-unboxed` `UnboxedMaybeRef` ADT borrow) | **Pass** (**326 / 326** in Rc + Arc) |
| TAST end-to-end suite | `npm run test:tast` | **Pass** (**47 / 47** in Rc + Arc) |
| CLI, daemon, native smoke & host identity | `npm run test:cli && npm run test:daemon && npm run test:native && npm run check:identity` | **Pass** (6/6 CLI, 7/7 daemon, 152 modules / 312 identical files native smoke, 7/7 JS vs native byte-for-byte identity + warm mtime preserved) |
| Upstream passing fixtures (embedded `mu`) | `npm run test:passing -- --dev --jobs 2` | **Pass** (**309 / 309** passed, 0 failed, 59 skipped) |
| Sibling `purust-*` library ecosystem | `npm run test:libraries` (incl. `purust-node-fs` `Drop` borrow fix and `purust-node-http` slow-sender `Stream.pipe` 2 MiB POST test) | **Pass** (**57 / 57** library suites passed, 0 failed) |
| Packaging, CI tools, embed, launcher, install & Nix flake | `npm run check && npm run test:package && npm run test:ci-tools && npm run test:embed && npm run test:launcher && npm run test:install` + `nix flake show --all-systems --no-update-lock-file` | **Pass** (354 modules, CodeGen hub=729 lines, 46 docs, 30 packaged files, 27/27 CI tools, 1/1 embed, 4/4 launcher, 3/3 install, 3 Nix platforms) |
| `polypurs` CI benchmark & runtime guardrail | `npm run check:bench-guard -- --skip-dev-run` (`AppWip`, 150 cases) | **Pass** (305 modules, `2011 ms` cold compile, `12079.4 KiB` emitted Rust, **150 / 150** exact oracles, `5.85 ms` runtime, `G(purust/C -O3) = 1.5391x`) |
| `DagCompact` 10-graph interleaved A/B/C (`v1.2.0` vs `v1.3.0` vs `v1.4.0`, `vertices` mode, median of 3, exact digest parity) | `mem compact` across all 10 graphs + `mem round1` + `foldc tree2 1M` (with post-fold checks) | **-20.1% to -50.2%** fold time vs `v1.2.0` and **-20.6% to -49.5%** vs `v1.3.0` on all 10 `compact` graphs (`tree2 1M` `1.487 s -> 0.944 s` `-36.5%`, `dense32` `1.374 s -> 0.693 s` `-49.5%`, `chain 1M` `1.272 s -> 1.010 s` `-20.6%`); `round1` `-12.7%` to `-15.5%`; full `foldc tree2 1M` with post-fold checks `10.068 s -> 7.234 s` (**-28.1%** vs `v1.3.0`, **-22.4%** vs `v1.2.0`) |

## 2026-12-27: Miri Soundness Integration & Post-`v1.3.1` Compilation Qualification

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchains**: stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`) + nightly Miri (`miri 0.1.0`, Stacked Borrows, Tree Borrows, `-Zmiri-strict-provenance`, leak and data-race checks)
- **Node.js**: `v24.8.0` (V8)

### Miri soundness & regression verification

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Full Miri soundness suite (`perceus_ptr` local/threaded + unmodified generated core `Rc`/`Arc` + real `purust-*` FFI `Rc`/`Arc`) | `npm run test:miri -- --require-libs` (Stacked Borrows + Tree Borrows + `-Zmiri-strict-provenance` + leak + data-race checks) | **Pass** (**12 / 12** suites, 0 UB, 0 provenance violations, 0 leaks, 0 data races; wired into `.github/workflows/ci.yml`) |
| Soundness & codegen fixes uncovered during Miri qualification | `FuncNRepr` union provenance (`CompactFuncN`), `PursStringRepr` union strict provenance, `perceus_ptr` `Release`/`Acquire` slab drop ordering, `ShowRecord` `E0282`, `AutoGpuZip` `IntItemsRef::Numbers` `E0308` | **Fixed & covered** (`tests/miri.mjs`, `tests/codegen/show-record-unboxed-fields.mjs`, `tests/codegen/auto-gpu-zip.mjs`) |
| `polypurs` CI benchmark & runtime guardrail | `npm run check:bench-guard -- --skip-dev-run` (`AppWip`, 150 cases) | **Pass** (305 modules, `1721 ms` cold compile, **150 / 150** exact oracles, `5.58 ms` runtime, `G(purust/C -O3) = 1.49x`) |
| `polypurs` `Frontend` (`mu` Rust host, 5 scenarios) | `2026-12-27-frontend-mu-v130.json` (3 rounds, calm host) | `2.23 s ->` **`1.87 s`** (`0.03x /purs`); `b8x` cold `1.64 s ->` **`1.33 s`** |
| `polypurs` `Focus on b8x` (2,711 modules, cold + 3 incremental edits) | `2026-12-27-purust-focus-b8x.json` (1 warmup + 3 rounds) | `mu` `1.98 s ->` **`1.66 s`** (`0.034x /JS`); `purust` Release `158.66 s ->` **`138.99 s`** (`2.88x /JS`, `-19.67 s`, 3 inc `44.39 s` = `1.99x /JS`); `purust --dev` `28.68 s ->` **`26.90 s`** (`0.56x /JS`, 3 inc `5.93 s`); `purust --dev --daemon` `27.51 s ->` **`26.63 s`** (`0.55x /JS`, warm no-op `7.50 ms`) |

## 2026-12-27: v1.3.1 Patch Qualification (`mu` Scoped Type Vars & `TransitiveDctorExportError`, `Stream.pipe` FIFO Streaming Fix)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc` stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)

### Key empirical fixes and regression suites verified for `v1.3.1`

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Embedded `mu` scoped type variables (`ST.run` / higher-rank shadowing) & `TransitiveDctorExportError` | `mu/scripts/test.sh` (Section 21: 27 parity tests vs `purs 0.15`) + 16 external typecheck probes | **70 / 70 Pass** (`mu` suite), **16 / 16 Pass** (100% parity with `purs 0.15`, 0 false rejections) |
| `Stream.pipe` FIFO flowing drain & HTTP EOF queue ordering | `purust-node-streams/bin/test` (5 suites incl. `testPipeNoDuplicate`, `testPauseResumeOrder`) + `purust-node-http/bin/test` (incl. 2 MiB `testLargePipeEchoPost`) + 38x 5 MiB / 20 MiB random binary POST stress test across HTTP TCP, Unix socket, and `rustls` TLS | **Pass** (**38 / 38** byte-exact SHA-256 matches, 0/38 corruptions) |
| `purust` CLI, package, runtime, codegen, docs & Nix flake | `npm run check && npm run test:package && npm run test:embed && npm run test:launcher && npm run test:install && npm run test:ci-tools && npm run test:codegen` + `nix flake show --all-systems --no-update-lock-file` | **Pass** |

## 2026-12-26: v1.3.0 Release Qualification (`--lib` Mode, Lock-Free `FuncN`, `__TEXT` Compaction, `STCell`, `TaskArena`, Parametric `AdtMonomorph`)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc` stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)

### Key empirical measurements and regression suites verified for `v1.3.0`

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Self-hosted Rust fixed point | `tools/build-native.sh --self-host` (658 modules) | **Pass** (**829 / 829** byte-identical `.rs` and `Cargo.toml` files; `210 MB` binary, `25.1 s` Stage 2 emit) |
| `perceus_ptr` runtime (`STCell`, `PhaseArena::task_scope`, `is_unique_raw_u32`) | `npm run test:runtime` (local + `--features threaded`) | **Pass** (13/13 local + 20/20 threaded) |
| Codegen, FFI & multi-type optimization suites | `npm run test:codegen` (incl. `starray-stcell-and-private-workers`, `text-compaction-and-record-descriptors`, `lockfree-func-and-borrowed-closures`, `vague4-task-arena-and-adt-monomorph`) | **Pass** (**322 / 322** in Rc + Arc) |
| CLI, `--lib`, `--locked`, daemon & host identity | `npm run test:cli && npm run test:daemon && npm run test:native && npm run check:identity` | **Pass** (6/6 CLI, 7/7 daemon, 312/312 native smoke files, 7/7 JS vs native identity) |
| Upstream passing fixtures (embedded `mu`) | `npm run test:passing` | **Pass** (**309 / 309** passed, 0 failed) |
| Sibling `purust-*` library ecosystem | `npm run test:libraries` + `fetch-bootstrap.mjs --verify-libs ..` | **Pass** (**57 / 57** library suites passed, 57/57 pinned SHAs matched) |
| `polypurs` 148 Stable in-process runtime parity | 3-pass calm-host A/B vs `v1.2.0` + `ArrayIndexing` | **Pass** (`5.232 ms` vs `5.282 ms` baseline = **`0.9905x`**, 0 regressions; `ArrayIndexing` `0.0435 ns/access`) |
| Native compiler binary compaction & throughput (`mu`) | `mu-purust/bin/mu` (2,705-module cold compile, 3 runs) | `__TEXT` `29.84 MB -> 19.73 MB` (**-33.9%**), real `2.14 s -> 1.33 s` (**1.61x**), user `16.62 s -> 8.97 s` (**1.85x**), cycles **-48.4%**, RSS **-6.9%** |
| Conventions, docs, sync & charts | `npm run check` | **Pass** (344/344 modules <= 800 lines, CodeGen hub=724 lines, 46 docs, 7 SVGs) |

## 2026-12-26: v1.2.0 Release Qualification (O(n^2) Fixes, `mu` Typechecker Parity, Persistent Daemon, `rustls`, HTTP/1.1, IPC, POSIX Signals)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc` stable release profile (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)

### Key empirical fixes and regression suites verified for `v1.2.0`

| Area | Measurement / Suite | Result |
| --- | --- | --- |
| Recursive closure adapter chaining (`bindList`) | `tests/codegen/recursive-closure-adapter-no-chaining.mjs` + 16k microbench | **Pass** (Rc + Arc); 16k recursive bind `1983 ms -> 0.96 ms` (**2066x**), `2034 ms -> 1.93 ms` (**1054x**) |
| `STArray.unsafeFreeze` / `freeze` borrowed reads (`nubBy`) | `tests/codegen/starray-freeze-borrowed-reads.mjs` + 8k record `nubBy` | **Pass** (Rc + Arc, 5 aliasing fallbacks); 8k record `nubBy` `161.86 ms -> 0.49 ms` (**330x**) |
| `UnboxedRecord` / `UnboxedClosedRecord` Perceus disassembly | `tests/codegen/unboxed-rec-ret-perceus-disassembly.mjs` + `Salmon.Op.Dag` | **Pass** (Rc + Arc, `Rc::strong_count == 1`); `tree2 500k` `7416 ms -> 3530 ms` (**2.10x**), `chain 100k` `788 ms -> 535 ms` (**1.47x**) |
| Embedded `mu` `EscapedSkolem` & `TransitiveExportError` | `mu/scripts/test.sh` (Section 21: 20 parity tests vs `purs 0.15`) | **63 / 63 Pass** (0 failures) |
| PBO `unsafePartial` wrapper unwrapping | `spago test -p backend-optimizer` | **Pass** |
| `--locked` reproducible Cargo builds | `npm run test:cli` (`tests/cli.mjs`) | **Pass** (JS + native hosts) |
| `rustls` HTTPS + HTTP/1.1 streaming & keep-alive | `purust-node-http/bin/test` (256 KB `Content-Length`, chunked, keep-alive, zero OpenSSL) | **Pass** (0 `native-tls` / OpenSSL links) |
| Unix domain (IPC) sockets | `purust-node-net/bin/test` (`listenIpc`/`connectIpc`/`addressIpc`) | **Pass** |
| POSIX OS signals (`sigaction` + self-pipe) | `purust-node-process/bin/test` (live `SIGUSR1` + `SIGTERM` interception) | **Pass** |
| Persistent build daemon (`--daemon`, `PhaseArena::enter_process`) | `node --test tests/daemon.mjs` | **Pass** |
| Conventions, docs, sync & charts | `npm run check` | **Pass** (340/340 modules <= 800 lines, CodeGen hub=744 lines, 46 docs, 7 SVGs) |

## 2026-12-17: v1.0.0 Major Release Qualification (151/151 Stable + Self-Hosted Fixed Point + 3-Platform CI)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: local typed CoreFn fork (`purs 0.15.17`)

### `polypurs` 151-benchmark validated runtime & compilation summary

Official published baselines in `polypurs/README.md` (**151 / 151 Stable**, 0 WIP):

| Column | Cases | Total | `/C (-O3)` | `/JS (purs)` | `μ/C` | `G/C` | `Q₂/C` | `Q₄/C` | `G/JS` | `Q₄/JS` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **`purust`** | **151 / 151** | **15.35 ms** | **`0.61×`** | **`0.045×`** | **`1.19×`** | **`0.91×`** | **`1.08×`** | **`3.62×`** | **`0.013×`** | **`0.93×`** |
| `gopurs` (ref) | 151 / 151 | 23.24 ms | `0.93×` | `0.068×` | - | - | - | - | - | - |
| `C -O3` + `simdjson` (ref) | 151 / 151 | 25.03 ms | `1.00×` | `0.073×` | `1.00×` | `1.00×` | `1.00×` | `1.00×` | - | - |
| `Rust FFI (imp.)` | 151 / 151 | 51.62 ms | `2.06×` | `0.15×` | - | - | - | - | - | - |
| `Rust FFI (FP)` | 151 / 151 | 102.95 ms | `4.11×` | `0.30×` | - | - | - | - | - | - |
| `F#→Fable` | 151 / 151 | 181.89 ms | `7.27×` | `0.53×` | - | - | - | - | - | - |
| `purs JS` (V8 ref) | 151 / 151 | 340.71 ms | `13.61×` | `1.00×` | - | - | - | - | `1.00×` | `1.00×` |

- **`b8x` end-to-end compilation (2,711 modules, cold + 3 incremental edits)**:
  `purust --dev`: **`27.11 s`** (`0.56× /JS` vs `purs 48.21 s`; `21.13 s` cold + `5.98 s` across 3 single-file edits, faster than Iris's `7.07 s` incremental total); `purust` Release: `158.66 s` (`109.17 s` cold + `49.49 s` across 3 edits, `1.76 s`–`1.77 s` single-file entry rebuilds).

### Compiler, self-host fixed point, runtime, and release qualification suites

| Suite | Command | Result |
| --- | --- | --- |
| Self-hosted Rust fixed point | `tools/build-native.sh --self-host` + JS vs native 598-module diff | **766 / 766** byte-identical `.rs` and `Cargo.toml` files (`bin/purust.js` == Stage 1 == Stage 2; 25.8 s backend compile) |
| Conventions, docs, sync & charts | `npm run check` | **Pass** (290 PureScript modules, CodeGen hub=750 lines, 44 docs, 27 packaged files, 290/290 module rows, 14/14 SVGs) |
| Bootstrap manifest & pins | `npm run checksums` + `fetch-bootstrap.mjs --verify-libs ..` | **Pass** (57 / 57 pinned `purust-*` libraries verified) |
| npm package surface | `npm run test:package` | **Pass** (29 files, 1.58 MiB packed, 8.82 MiB unpacked, 0 runtime deps) |
| Embedded runtime & launcher | `npm run test:embed && npm run test:launcher` | **Pass** (1/1 embed, 4/4 launcher including `PURUST_NATIVE` and fallback) |
| Installer script | `npm run test:install` | **Pass** (3/3: `--help`, `--from-file`, loopback HTTP SHA-256 verification & tamper rejection) |
| CI & release tooling | `npm run test:ci-tools` | **Pass** (18/18 unit tests across `tools/ci`, `tools/release`, `tools/checks`) |
| Pointer runtime (`perceus_ptr`) | `npm run test:runtime` | **Pass** (9/9 local Rc + 11/11 threaded Arc) |
| Codegen & idiomatic FFI suite | `npm run test:codegen` | **Pass** (**168 / 168** tests in Rc + Arc) |
| CLI end-to-end suite | `npm run test:cli` | **Pass** (4/4 across JS and native hosts) |
| Host output identity | `npm run check:identity -- --require-examples` | **Pass** (**330 / 330** byte-identical files across 7 scenarios + warm mtime preserved) |
| TAST end-to-end suite | `npm run test:tast` | **Pass** (**47 / 47** suites across Rc + Arc) |
| Native 152-module parity & smoke | `npm run test:native` | **Pass** (**312 / 312** byte-identical generated files + verified app execution) |
| Autonomous passing fixtures (embedded `mu`) | `npm run test:passing -- --dev --jobs 4` | **309 / 309** active upstream passing fixtures passing natively with zero `purs` binary (53 `mu`-frontend exclusions + 6 JS-only exclusions documented in `tools/passing-fixtures.mjs`) |
| Offline packaged release smoke | `release-prepare.mjs --preview` + `shasum -a 256 -c` + `release-smoke.mjs --package ... --native ... --hosts javascript,native --require-examples` | **Pass** (10/10 SHA-256 checksums, offline tarball install, JS + native hosts, `purust init`, warm mtime, `--threaded`, idiomatic FFI + error diagnostics, `hello-world`, `hello-ffi`) |
| CI 3-layer benchmark guardrail | `npm run check:bench-guard -- --compiler bin/purust-native` | **Pass** (303 modules, 1894 ms cold Release, 980 ms `--dev`, 1821 ms warm mtime-preserved, 148/148 exact oracles, C11 macro-40 and calibrated runtime within budget) |

## 2026-12-10: General Optimization Campaign (146/146 Stable, `G/C = 1.15×`, `Q₄/JS = 0.98×`)

- **Platform**: macOS arm64 (Apple M4 Pro, 14 physical CPUs: 10 performance + 4 efficiency)
- **Rust toolchain**: `rustc 1.96.0 (ac68faa20 2026-05-25)` (`opt-level = 3`, `lto = "thin"`, `debug = false`)
- **Node.js**: `v24.8.0` (V8)
- **TAST `purs`**: local typed CoreFn fork (`purs 0.15.17`)

### `polypurs` 146-benchmark validated runtime campaign (2026-12-10)

Protocol: frozen release builds via `bin/purust-native`, 3 independent sequential OS processes on quiet CPU, exact oracle + SHA-256 validation across all **146 / 146 Stable** benchmarks (0 WIP, 0 missing cells, all 5 Rust columns complete; archived in `polypurs/docs/benchmark-results/2026-12-10-rust-146-benchmarks.json`).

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

### `polypurs` 146-benchmark full-5-column validated runtime campaign (2026-12-09)

Protocol: frozen release builds via `bin/purust-native`, 3 independent sequential OS processes per column on quiet CPU, exact oracle + SHA-256 validation across all **730 / 730** runs (5 Rust columns × 146 benchmarks, 0 missing cells, 146/146 **Stable**, 0 WIP; archived in `polypurs/docs/benchmark-results/2026-12-09-rust-146-benchmarks-full5.json`).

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

### `polypurs` 106-benchmark validated runtime campaign (2026-12-08 v2)

Protocol: frozen release builds via `bin/purust-native`, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `polypurs/docs/benchmark-results/2026-12-08-rust-106-benchmarks-v2.json`).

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

### `polypurs` 106-benchmark validated runtime campaign (2026-12-08)

Protocol: frozen release builds via `bin/purust-native`, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `polypurs/docs/benchmark-results/2026-12-08-rust-106-benchmarks.json`).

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

### `polypurs` 106-benchmark validated runtime campaign (2026-12-07)

Protocol: frozen release builds, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `polypurs/docs/benchmark-results/2026-12-07-rust-106-benchmarks.json`).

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

### `polypurs` 106-benchmark validated runtime campaign

Protocol: frozen release builds, 3 independent processes per campaign, exact oracle validation on all 106/106 cases, median per row across the 3 processes (archived in `polypurs/docs/benchmark-results/2026-12-06-rust-106-benchmarks.json`).

| Group | Cases | `purust` | vs C `-O3` + `simdjson` | vs `purs` JS (V8) | vs `backend-es` (V8) |
| --- | ---: | ---: | ---: | ---: | ---: |
| **Stable** (`≤ 1.50×` /C, `≤ 1.20×` /Go) | 8 | **13.61 ms** | **`0.94×`** (`14.42 ms`) | **`0.082×`** (`166.10 ms`) | - |
| **WIP** | 98 | **23.35 ms** | `2.62×` (`8.91 ms`) | **`0.28×`** (`84.53 ms`) | - |
| **Total** | **106 / 106** | **36.96 ms** | **`1.58×`** (`23.33 ms`) | **`0.15×`** (`250.63 ms`) | **`0.22×`** (`166.18 ms`) |

- **`Stable` benchmarks (8)**: `Fibonacci` (`0.12 μs`), `Ackermann` (`16.93 μs`), `Red-Black Tree` (`1441.39 μs`), `pure/mutual-rec-1000` (`35.51 μs`), `number/math-chain-10000` (`36.53 μs`), `array/sortWith-records-2000` (`38.71 μs`), `int/bits-hash-10000` (`96.05 μs`), `JSON to Typed AST` (`11947.54 μs`) (`Q₄/C = 1.50×`, `G/C = 0.95×`).
- **Equal-weighted distribution across all 106 cases**: **`G/JS = 0.38×`** (**2.63× faster** than `purs` JS in geometric mean) and **`Q₂/JS = 0.56×`** (**1.79× faster** than `purs` JS at the median).
- **Progress over the campaign**:
  - Full 106-benchmark total dropped from **`77.23 ms`** (pass 1) to **`36.96 ms`** (**2.09× speedup**), with `AppAll` (103 in-process benchmarks) dropping from **`108.37 ms`** initial unblocked baseline to **`49.92 ms`** (pass 1) to **`15.29 ms`** (**7.09× cumulative speedup**), and `JSON to Typed AST` improving from **`17.84 ms`** to **`11.95 ms`** (`1.49×`, faster than `gopurs` at `12.69 ms`).
