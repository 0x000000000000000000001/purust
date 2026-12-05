# b8x integration tests

These tests qualify purust against the neighboring b8x application and the real
`purust-*` libraries. They retain their generated Rust, command logs and
`report.json` files in the printed output directory, including failed runs.

Run the complete group from the purust repository after `npm run build`:

```sh
node --test tests/integration/*.mjs
```

The expected checkout layout is `htdocs/purust/purust`, sibling library ports in
`htdocs/purust/purust-*`, and `htdocs/b8x`. Prepare b8x's `run/bak/rust` profile and
its dependencies through the b8x workflow before running these tests. The tests
require existing directories; they do not create a replacement application
workspace when this setup is absent.

| Tests | Required environment |
| --- | --- |
| `crypto-hash-ffi.mjs`, `uuid-ffi.mjs` | Running Docker container `core-api-cli-1`, with Node.js, Rust/Cargo and b8x's JS dependencies (`xxhash-wasm` and `uuid` respectively). |
| `datetime-instant-ffi.mjs`, `foreign-object-foldm.mjs` | The same Docker container, with Node.js and Rust/Cargo. |
| `crypto-hash-tast.mjs` | The same Docker environment, `xxhash-wasm`, b8x's Rust `spago.lock` and sources, and the PureScript TAST fork. |
| `json-read-object.mjs`, `json-read-bigint.mjs` | b8x's Rust `spago.lock` and sources (including `yoga-json`), the PureScript TAST fork, Node.js and local Rust/Cargo. Docker is optional via `--docker`. |

Docker tests expect the host `b8x/run/bak` directory to be mounted at
`/var/www/b8x/run/bak`. Its `rust/output` directory must already exist, and
`run/bak/js/node_modules` must contain the JS reference dependencies. Cargo tests
use the offline dependency cache; the UUID and hash fixtures also fetch their
Cargo dependencies before their first build.

For TAST tests, set `PURS` to the fork's executable, or keep exactly one compiled
`purs` under `htdocs/purescript/.stack-work/dist`. These tests use its enriched
TAST output, not upstream CoreFn.

Individual runs and output overrides:

```sh
node tests/integration/datetime-instant-ffi.mjs
node tests/integration/json-read-object.mjs --docker
PURUST_JSON_OUTPUT=../../b8x/run/bak/rust/output \
  node tests/integration/json-read-bigint.mjs --docker
```

`PURUST_UUID_OUTPUT` and `PURUST_JSON_OBJECT_OUTPUT` also select existing output
directories. Docker runs require those directories to lie inside the b8x mount.
The BigInt test uses the system temporary directory by default for local runs.
The PureScript fixtures remain in `tests/tast/fixtures`; the foreign-object Rust
fixture remains in `tests/codegen/fixtures`.
