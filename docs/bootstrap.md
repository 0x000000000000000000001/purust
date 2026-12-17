# Bootstrap and host builds

`purust` is written in PureScript and supports three compiler hosts from the
same `src/` tree:

1. **Primary native binary (`bin/purust-native`)**: self-hosted Rust build
   compiling PureScript + embedded `mu` + `purescript-backend-optimizer` to
   native Rust via `purust` itself (`npm run build:native`, with `--self-host`
   for Stage 1 / Stage 2 byte-identical fixed-point verification). Requires
   only Rust 1.85+ / Cargo (and either an existing `bin/purust-native` seed or
   Node.js + `bin/purust.js` for the first bootstrap).
2. **JavaScript host (`bin/purust.js`)**: minified bundle built via Spago +
   esbuild for Node.js 22+ (`PURUST_JS=1`).
3. **Optional Go host fallback (`npm run build:native:go`)**: compiles the same
   sources through [`gopurs`](https://github.com/0x000000000000000000001/gopurs)
   and Go (`tools/build-native-go.sh`) for cross-host comparison.

## Pinned inputs

All sibling repository pins (`purescript`, `purescript-backend-optimizer`, `mu`,
`altbak.pub`, and the 57 `purust-*` Rust library ports) are recorded in
[`bootstrap-sources.json`](../bootstrap-sources.json). Fetch or validate them
with:

```bash
node tools/ci/fetch-bootstrap.mjs --deps --libs all
npm run checksums
```

## Building the self-hosted native host (`bin/purust-native`)

Prerequisites: Rust 1.85+ (`rustc` + `cargo`), sibling checkouts of `mu`,
`purescript-backend-optimizer`, and `purust-*` libraries, plus either a seed
`bin/purust-native` or Node.js 22+ with `bin/purust.js`.

```bash
npm run build:native
# With Stage 1 == Stage 2 byte-identical fixed-point verification:
bash tools/build-native.sh --self-host
```

Override sibling repository paths via environment variables if using custom
worktrees:

```bash
PURUST_PBO_DIR=/path/to/purescript-backend-optimizer \
PURUST_MU_DIR=/path/to/mu \
PURUST_LIBRARY_ROOT=/path/to/purust-libs \
npm run build:native
```

`tools/build-native.sh` runs `node tools/embed-native-runtime.mjs` when Node.js
is available so `src/Purust/Version.purs`, `src/Purust/Runtime.rs`, and
`src/Purust/Runtime.go` always match `package.json` and `runtime/perceus_ptr/`.
Pass `--target linux-amd64|linux-arm64|darwin-arm64` (or a Rust triple) to
select a specific build target, or `--dev` for a fast debug compiler build.

## Building the JavaScript host (`bin/purust.js`)

Prerequisites: Node.js 22+ and npm.

```bash
npm ci           # Installs devDependencies and runs `prepare` -> `npm run build`
npm run build    # Regenerates embedded runtime files + `spago build` + minified bundle
```

## Optional Go host build

```bash
npm run build:native:go
```

Requires Go 1.25+ and a `gopurs` binary (`GOPURS_BIN`).

## Verifying host identity

Verify that the JavaScript host and native host emit byte-for-byte identical
Rust crates and Cargo manifests across `purust init` (release, `--dev`,
`--threaded`), `examples/hello-world`, `examples/hello-ffi`, and fresh TAST
modules:

```bash
npm run check:identity -- --require-examples
npm run test:native
node tests/native/emission.mjs
```
