# Bootstrap and host builds

`purust` is written in PureScript and supports three compiler hosts from the
same `src/` tree:

1. **Default native binary (`bin/purust-native`)** — PureScript + embedded `mu`
   + `purescript-backend-optimizer` compiled to a standalone native executable
   via [`gopurs`](https://github.com/0x000000000000000000001/gopurs) + Go.
2. **JavaScript host (`bin/purust.js`)** — bundled via Spago + esbuild for
   Node.js (`PURUST_JS=1`).
3. **Experimental self-hosted Rust binary (`bin/purust-rust`)** — `purust`
   compiling itself to Rust (`npm run build:native:rust`, with `--self-host` for
   2-stage fixed-point verification).

## Pinned inputs

All sibling repository pins (`purescript`, `purescript-backend-optimizer`, `mu`,
and the 57 `purust-*` Rust library ports) are recorded in
[`bootstrap-sources.json`](../bootstrap-sources.json). Validate the manifest
with:

```bash
npm run checksums
```

## Building the default native host (`bin/purust-native`)

Prerequisites: Go 1.25+, a local `gopurs` binary (`GOPURS_BIN` or sibling
`../../gopurs/gopurs/bin/gopurs`), and sibling checkouts of
`purescript-backend-optimizer`, `mu`, and the `gopurs-*` compiler-side ports
used to compile `purust` itself.

```bash
npm run build:native
```

Override sibling repository paths via environment variables if using worktrees:

```bash
PURUST_PBO_DIR=/path/to/purescript-backend-optimizer \
PURUST_MU_DIR=/path/to/mu \
GOPURS_BIN=/path/to/gopurs \
npm run build:native
```

`tools/build-native.sh` runs `node tools/embed-native-runtime.mjs` first so
`src/Purust/Version.purs`, `src/Purust/Runtime.go`, and `src/Purust/Runtime.rs`
always match `package.json` and `runtime/perceus_ptr/`.

## Building the JavaScript host (`bin/purust.js`)

Prerequisites: Node.js 22+ and npm.

```bash
npm ci           # Installs devDependencies and runs `prepare` -> `npm run build`
npm run build    # Regenerates embedded runtime files + `spago build` + `spago bundle`
```

## Experimental self-hosted Rust host (`bin/purust-rust`)

```bash
npm run build:native:rust
# Or run 2-stage byte-identity fixed-point check:
node tools/build-native.mjs --self-host
```

## Verifying host identity

Verify that the JS host and native host emit byte-for-byte identical Rust across
fresh TAST modules and 12 compiler option scenarios:

```bash
npm run test:native
node tests/native/emission.mjs
```
