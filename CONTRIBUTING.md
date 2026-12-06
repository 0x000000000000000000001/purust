# Contributing

Thanks for helping with purust. Small, tested changes with clear evidence are
preferred over broad refactors. AI-assisted contributions are welcome as long as
they are reviewed, tested, and backed by concrete verification.

By participating, you agree to follow the [Code of Conduct](CODE_OF_CONDUCT.md).

## Development setup

Application users need the standalone `purust` binary and a Rust toolchain
(`cargo` / `rustc`) ([quickstart](docs/quickstart.md)). For compiler development
and running the full repository test suites:

- Rust (`rustc` + `cargo` 1.80+);
- Node.js 24+ for the JavaScript host (`bin/purust.js`) and Node test runners;
- Go 1.25+ and a local [`gopurs`](https://github.com/0x000000000000000000001/gopurs)
  binary to build `bin/purust-native` via `npm run build:native`;
- Optional: the typed PureScript compiler fork (`PURUST_PURS` / `~/.local/bin/purs`)
  for `--from-corefn` fixture runs (`./bin/test`).

Install compiler development dependencies and rebuild hosts:

```bash
npm ci                 # Build bin/purust.js
npm run build:native   # Build bin/purust-native (mu + PBO + purust via gopurs)
```

## Checks

Start with the fast checks that do not require sibling library checkouts:

```bash
npm run check:docs
npm run test:package
npm run test:embed
npm run test:launcher
npm run test:codegen
npm run test:runtime
npm run test:cli
```

With the sibling checkouts (`purescript-backend-optimizer`, `mu`, and `purust-*`
library ports) available:

```bash
npm run test:tast
npm run test:native
node tests/native/emission.mjs
./bin/test --keep-going
./bin/modtest --keep-going
```

See [docs/testing.md](docs/testing.md) for the complete test matrix.

## Code and documentation

- Keep responsibilities aligned with [docs/internals/module-map.md](docs/internals/module-map.md)
  and update the matching row in the same commit as any module change.
- Run `npm run check:docs` after editing documentation or adding/removing
  modules under `src/`.
- Do not commit generated build artifacts, caches, Cargo `target/` directories,
  or platform binaries (`bin/purust-native`, `bin/purust-rust`).
- Update `CHANGELOG.md` for user-visible changes.
- Update `docs/publication-scope.md` when a public compatibility commitment
  changes.

## Benchmarks

Read [docs/benchmark-protocol.md](docs/benchmark-protocol.md) before publishing
any performance numbers. Always measure against a frozen release build with
validated oracles and report host, toolchain, sample count, and comparison
baselines from [`altbak.pub`](https://github.com/0x000000000000000000001/altbak.pub).

## Pull requests

A pull request should include:

- the problem and the chosen scope;
- the exact commands and test results used to validate it;
- any changes to generated Rust output;
- compatibility or migration impact;
- documentation and changelog updates when relevant.

Security reports must follow [SECURITY.md](SECURITY.md), not the public issue
tracker.

## License

Contributions are accepted under the repository's MIT License. By submitting a
change, you confirm that you have the right to license it under those terms.
