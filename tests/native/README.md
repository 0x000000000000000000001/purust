# Native compiler tests

Run these commands from the repository root. Build the JS and native hosts
before comparing them; use `PURUST_NATIVE=/path/to/binary` to select a native
binary and `PURUST_PURS=/path/to/purs` to select the TAST compiler fork.

```bash
npm run test:native
node tests/native/emission.mjs
```

`smoke.mjs` compares generated sources from both hosts, compiles the result,
and checks its output. `emission.mjs` exercises threaded emission scenarios.
Their PureScript and FFI inputs live in `fixtures/`.

## Rust compiler contracts

`compiler/` holds differential tests against a generated Rust compiler
workspace. Each runner has its Rust test source beside it. These tests
check native FFI behavior against the PureScript implementation; they are
separate from the application code generation tests in `../codegen/`.

Retain a compiler workspace with:

```bash
npm run build:native:rust -- --keep-workspace
```

Pass the printed workspace's `rust/` directory to a test:

```bash
node tests/native/compiler/box-unbox.mjs /path/to/workspace/rust
node tests/native/compiler/tast-module.mjs /path/to/workspace/rust /path/to/frozen-output
```

`source-usage`, `tast`, `tast-module`, `type-render`, and `type-table` also
require a frozen TAST output directory as their second argument. The
other runners only need the generated compiler. Stale compiler sources
are rejected by the contract checks.

The contract runners share the compiler's Cargo target directory, so run
them sequentially. Most retain temporary workspaces and print their paths
for inspecting the generated test source and build logs. Set
`PURUST_NATIVE_TMPDIR` to choose their parent directory.
