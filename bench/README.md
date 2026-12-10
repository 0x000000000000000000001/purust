# Benchmarks and allocation diagnostics

Run these tools from the repository root. Published reference timings and the
benchmark protocol live in the
[altbak.pub README](../../../altbak.pub/README.md). Instrumented runs are for
profiling and diagnosis only; they do not replace the official baselines.

The JSON corpus tools require Python 3, Rust/Cargo, a built `purust` compiler,
and the sibling `../../altbak.pub` repository (harness and corpus). The Node.js
scripts require project dependencies. All outputs are written to the workspaces
passed on the command line, outside these tool sources.

## Build and measure the JSON corpus

| Tool | Role |
| --- | --- |
| [build-json.py](build-json.py) | Rebuild the corpus with the official `altbak` drivers, verify input checksums, and optionally preserve the binary via `--snapshot`. |
| [paired.py](paired.py) | Run all six phase permutations, verify oracle outputs and sample counts, and report medians; accepts preserved Go/C binaries and a Rust reference binary. |
| [consume-json.py](consume-json.py) | Build a separate variant including the PureScript consumer inside the timed window (distinct scope from the published JSON cell). |

```bash
python3 bench/build-json.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4
python3 bench/paired.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4 \
  --corpus ../../altbak.pub/test/fixtures/json-decoding/corpus.json \
  --go /path/to/benchmark-go --c /path/to/benchmark-c
```

Every Python tool accepts `--help` for its full argument list.

## Profile allocations

| Tool | Role |
| --- | --- |
| [instrument.py](instrument.py) | Patch a diagnostic workspace to count allocations, bytes, and time per pass or corpus case. `build-json.py` restores canonical sources. |
| [stages-json.py](stages-json.py) | Copy a workspace and attribute allocations and time to disjoint stages: text index, result construction, and remainder. |
| [allocation-stacks.py](allocation-stacks.py) | Copy a workspace and attribute allocations to call stacks during a combined pass. |
| [backtrace-main.rs](backtrace-main.rs) | Allocator template capturing a bounded sample of backtraces via `DIAG_BT_START`, `DIAG_BT_COUNT`, and `DIAG_BT_OUT`. |
| [aggregate-bt.py](aggregate-bt.py) | Aggregate backtraces emitted by that template and rank allocation sites. |

Use a dedicated workspace: instrumentation persists until the next rebuild.
To symbolize backtraces from the allocator template, compile with
`CARGO_PROFILE_RELEASE_DEBUG=true`.

```bash
python3 bench/instrument.py --workspace ../../altbak.pub/var/benchmark/json-decoding-rs4 \
  --purust bin/purust --corpus ../../altbak.pub/test/fixtures/json-decoding/corpus.json \
  --single-cases /tmp/json-single
python3 bench/aggregate-bt.py /path/to/allocations.log
```

## Inspect compiler internals

[dump-ir.mjs](dump-ir.mjs) writes the exact PBO-optimized neutral IR passed to
Rust code generation. It reads built JS modules from `output/`; pass `--syntax`
to strip type wrappers from the dump. Its temporary PBO cache is removed on
exit.

```bash
node bench/dump-ir.mjs /path/to/output Module.Name /tmp/module-ir.txt
```

[profile-native.mjs](profile-native.mjs) runs macOS `sample` for five seconds
at the start of a `--trace-phases` phase, then stops the diagnostic compile.
It reuses the TAST from a bootstrap workspace preserved with
`npm run build:native:rust -- --keep-workspace` and writes the profile, log,
and timestamped events into that workspace.

```bash
node bench/profile-native.mjs /path/to/purust-native-build-XXXXXX \
  "codegen PureScript.Backend.Optimizer.Semantics"
```

`PURUST_NATIVE` selects the compiler binary and `PURUST_PROFILE_NAME` sets the
output file prefix. For an instrumented binary, `PURUST_PROFILE_LINE` replaces
the phase marker with a custom diagnostic line prefix.
