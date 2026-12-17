# Benchmark protocol

All official runtime and compilation figures for `purust` follow the scientific
measurement protocol defined in [`altbak.pub`](https://github.com/0x000000000000000000001/altbak.pub).

## Rules

1. **Official baselines**: Always compare against the published rows in
   `altbak.pub/README.md` (`C -O3`, `gopurs`, `Rust FFI`, `JS FFI`, `backend-es`,
   `purs JS`). Never extrapolate from an isolated run without referencing the
   official suite baseline.
2. **Exact oracle validation**: Every benchmark binary must pass exact output
   oracle verification (`validated: true`) before its timing is accepted.
3. **Frozen release build**: Compile the target binary once in release mode
   (`rustc` `opt-level = 3`, `lto = "thin"`, `debug = false`), then measure the
   frozen binary across **3 independent OS processes** (`--run-only`) with zero
   competing background builds or tests.
4. **Statistical aggregation**: Report per-row median across the 3 independent
   processes, plus full-suite totals (`n=151/151`: 148 in-process `AppWip`
   benchmarks covering core, library, algorithmic, optics, MTL, `RowToList`,
   `Variant`, and existential fold workloads, plus 3 standalone diagnostics)
   and ratio distributions against C (`-O3`) and `purs` JS (`μ` mean, `Q₂`
   median, `Q₄` max, `G` geometric mean).
5. **Reproducibility metadata**: Archive the raw campaign JSON with host CPU/OS,
   `rustc`/`cargo` version, `purust` commit, sample count, and exact validation
   status.

## Running the suite in `altbak.pub`

From an `altbak.pub` checkout configured with `purust`:

```bash
# Build frozen release binary for all 148 in-process benchmarks
python3 bin/native/driver.py rust --wip-included --build-only

# Measure 3 independent validated processes on the frozen binary
python3 bin/native/driver.py rust --wip-included --run-only --runs 3

# Run the 3 standalone diagnostic benchmarks (ArrayIndexing, JsonTypedAst, JsonDecoding)
./bin/rust/run --test ArrayIndexing
./bin/rust/run --test JsonTypedAst
./bin/rust/run --test JsonDecoding
```

## CI compile-time and runtime guardrails

Every push and pull request runs `tools/ci-benchmark-guard.mjs` (the
`benchmark-guard` job in `.github/workflows/ci.yml`) against the pinned
`altbak.pub` revision in [`bootstrap-sources.json`](../bootstrap-sources.json):

- **Layer 1 (deterministic, zero timing noise)**: compiles `AppWip` (148 cases)
  in cold Release, warm incremental no-op (verifying `mtime` preservation), and
  optional `--dev`; checks `--profile-build` JSON integrity (`status === "completed"`,
  `>= 200` modules, `0` rewrite-limit warnings); enforces emitted Rust code-size
  budgets (`<= 1.25×` total, `<= 1.50×` max file) and general structural codegen
  sentinels; validates **148 / 148 exact oracles** via `validate.py`.
- **Layer 2 (compile-time ceilings)**: bounds cold Release, warm incremental,
  `--dev`, single-module, and `cargo build --release` wall times.
- **Layer 3 (noise-resistant runtime guardrails)**: compiles and runs the C11
  `-O3` 40-macro reference (`macro40.c`) on the same runner to check
  `G(purust / C)` independently of runner CPU speed, runs a calibrated Rust
  micro-loop across all 148 `AppWip` cases, and on pull requests performs
  same-runner interleaved A/B comparison (`--base-compiler`) against the latest
  successful `main` native binary.

Run it locally with:

```bash
npm run check:bench-guard -- --compiler bin/purust-native
```

## Regenerating README charts

After updating `altbak.pub/README.md` with validated campaign results:

1. Regenerate the `altbak.pub` charts (`node bin/gen-readme-charts.mjs`).
2. Update the matching published figures in `tools/gen-readme-charts.mjs` inside
   this repository and run `node tools/gen-readme-charts.mjs` to refresh
   `docs/assets/*.svg`.
