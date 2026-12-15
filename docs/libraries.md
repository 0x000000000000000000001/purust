# PureScript libraries (`purust-*`)

`purust` supports two kinds of PureScript packages:

- **Pure PureScript libraries** (no `foreign import`, or only unused/compiler-intrinsic foreign imports): work out of the box from the standard PureScript Registry with no override.
- **Libraries with JavaScript FFI** (such as `prelude`, `effect`, `console`, `arrays`, `strings`, `aff`, `argonaut-core`, `node-*`): need their corresponding `purust-*` Rust port declared under `workspace.extraPackages` in `spago.yaml`.

## How to wire libraries in your project

### Option A: Spago workspace (recommended for real apps)

Add the `purust-*` overrides under `workspace.extraPackages` in `spago.yaml` using the pinned revisions below, then run `spago fetch` once to populate `.spago/` and `spago.lock`:

```bash
spago fetch
purust --main Main -o app
```

Key points:

- You do **not** need `spago build` or an external `purs` binary: `purust` reads `spago.lock` and compiles all modules in memory with its embedded `mu` frontend.
- Include transitive FFI dependencies in `workspace.extraPackages` (for example, `strings` depends on `prelude` and `arrays`). Spago only fetches `extraPackages` entries that appear in your transitive `dependencies`, so you can safely paste the full block below or only the subset your project reaches.
- **Zero `Cargo.toml` needed for official ports:** `purust` ships built-in Cargo crate defaults for every official `purust-*` library (`Aff` / Tokio, `UUID`, `Random`, `Yoga.JSON`, `JS.BigInt`, `Regex`, `Node.*`, ...), and automatically switches from single-threaded `Rc` to multi-threaded `Arc` + Tokio whenever `Aff` or async FFI is reachable from `--main`.

### Option B: Local `path:` checkouts (zero Node.js, zero Spago)

Clone the needed `purust-*` repositories beside your project and point `workspace.extraPackages.<name>.path` at them (see [Quickstart Option A](quickstart.md#option-a-local-sibling-checkouts-zero-nodejs-zero-spago)).

> **Note on transitive dependencies without `spago.lock`:** `prelude`, `effect`, and `console` have no external PureScript dependencies, so cloning just those three works standalone. If you add a port that depends on pure PureScript packages (such as `maybe`, `either`, or `tuples`) without a `spago.lock`, you must also clone and list those pure dependencies under `workspace.extraPackages.*.path`. For larger dependency graphs, use Option A (`spago fetch`) so Spago resolves pure Registry packages automatically.

## Available `purust-*` ports

<!-- purust:libraries-catalog:start -->
Pinned revisions for `v1.0.0` from [`bootstrap-sources.json`](https://github.com/0x000000000000000000001/purust/blob/v1.0.0/bootstrap-sources.json) (57 ports):

<details>
<summary>Copy-pasteable <code>workspace.extraPackages</code> snippet (all 57 ports)</summary>

```yaml
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
    aff:
      git: https://github.com/0x000000000000000000001/purust-aff.git
      ref: db9aea0d339e1d461384ea57b433f934e7840adc
    argonaut-codecs:
      git: https://github.com/0x000000000000000000001/purust-argonaut-codecs.git
      ref: 70af215ac40c2b9663bba3c8da4cd8291931ff8e
    argonaut-core:
      git: https://github.com/0x000000000000000000001/purust-argonaut-core.git
      ref: 145d00bd743fa6fbeb482a6f09f01e9dc261d340
    arraybuffer-types:
      git: https://github.com/0x000000000000000000001/purust-arraybuffer-types.git
      ref: 1456471072a2c313d85233b8e75070ff62802f8a
    arrays:
      git: https://github.com/0x000000000000000000001/purust-arrays.git
      ref: 22f2d5583311bab06d125e8f1a14109bd7187537
    assert:
      git: https://github.com/0x000000000000000000001/purust-assert.git
      ref: fcadd5fffeb6489a658dbe6070097c8cb8db3c23
    avar:
      git: https://github.com/0x000000000000000000001/purust-avar.git
      ref: 1735eac18d40615c0d075f28ac8c0fc13c3762ad
    catenable-lists:
      git: https://github.com/0x000000000000000000001/purust-catenable-lists.git
      ref: 9b0df97a48161b204e4d830d6236224daeafa7d1
    console:
      git: https://github.com/0x000000000000000000001/purust-console.git
      ref: ad20fdf9cb7721390b91fe1da94439a9e1e349a6
    datetime:
      git: https://github.com/0x000000000000000000001/purust-datetime.git
      ref: 0bb77dcba5a017ea069d57c62484dd9b7c27dfce
    effect:
      git: https://github.com/0x000000000000000000001/purust-effect.git
      ref: 1fb2526e332e1400d3046f93cc9ddc8b9ae617a2
    enums:
      git: https://github.com/0x000000000000000000001/purust-enums.git
      ref: 0cc0ffab6ddc283ef14a03075786a829112b4cfd
    exceptions:
      git: https://github.com/0x000000000000000000001/purust-exceptions.git
      ref: f22ff109c82ee36bda45ab803d3055f84582c205
    exists:
      git: https://github.com/0x000000000000000000001/purust-exists.git
      ref: ae6c6dcf61d7d89586aa78201926320dd3ff335a
    foldable-traversable:
      git: https://github.com/0x000000000000000000001/purust-foldable-traversable.git
      ref: e626300b0b5358e57f41d2ba6d1fb1a2ac77b8b8
    foreign:
      git: https://github.com/0x000000000000000000001/purust-foreign.git
      ref: ee314477cb7a2c123fe317d5df4cde1a36272e25
    foreign-object:
      git: https://github.com/0x000000000000000000001/purust-foreign-object.git
      ref: 6dfaa000aa75e97f42543f7576244dd260fd545d
    free:
      git: https://github.com/0x000000000000000000001/purust-free.git
      ref: d012930997ea3c50c5b94e0ee4d9d4d8de3e70da
    functions:
      git: https://github.com/0x000000000000000000001/purust-functions.git
      ref: 9841d43028e176437e1da436b9f299b0e9e18b37
    integers:
      git: https://github.com/0x000000000000000000001/purust-integers.git
      ref: e723a2c638e9cf6478e296769fd1e31b32dae598
    js-bigints:
      git: https://github.com/0x000000000000000000001/purust-js-bigints.git
      ref: e524635b6579d7e49f469b17090ea71f52c851f2
    js-date:
      git: https://github.com/0x000000000000000000001/purust-js-date.git
      ref: f48447dc49e68dcb765952bc0fbc4efad4766c28
    js-promise:
      git: https://github.com/0x000000000000000000001/purust-js-promise.git
      ref: 85fba41b763b4a690b65f43c0488c0d8709ed5c7
    js-promise-aff:
      git: https://github.com/0x000000000000000000001/purust-js-promise-aff.git
      ref: 153bead86d67699e60cc97ba25e5af261feaa9ea
    lazy:
      git: https://github.com/0x000000000000000000001/purust-lazy.git
      ref: 7da5399490ccb85fca94dcd3f3a09e40b7d52283
    node-buffer:
      git: https://github.com/0x000000000000000000001/purust-node-buffer.git
      ref: b6de3a43b2e1523b17f60ebe2532cce211dc071e
    node-child-process:
      git: https://github.com/0x000000000000000000001/purust-node-child-process.git
      ref: f10df65dfdb5b283402cdf41c847407e65cbcc73
    node-event-emitter:
      git: https://github.com/0x000000000000000000001/purust-node-event-emitter.git
      ref: 289a8c6a388506cfdb161df5452813a4dd9b467f
    node-fs:
      git: https://github.com/0x000000000000000000001/purust-node-fs.git
      ref: 6e57fa89646ce32d308f7762196adc8b68cb1149
    node-http:
      git: https://github.com/0x000000000000000000001/purust-node-http.git
      ref: f61c926e3ae8b9689fe22b5de9b062e4d0c05c41
    node-net:
      git: https://github.com/0x000000000000000000001/purust-node-net.git
      ref: 2ad563ffa636f40d15a8b6ba2c3f543b113945a0
    node-os:
      git: https://github.com/0x000000000000000000001/purust-node-os.git
      ref: 6c896a1544aa72d2508a46f51ec4f9a301d6bf12
    node-path:
      git: https://github.com/0x000000000000000000001/purust-node-path.git
      ref: 6af428c93733f57f1dca844d5b997f786b72a861
    node-process:
      git: https://github.com/0x000000000000000000001/purust-node-process.git
      ref: 5569da196383f40c0180e703d5ebbac1b626ff1c
    node-streams:
      git: https://github.com/0x000000000000000000001/purust-node-streams.git
      ref: 3747481c0d416b172386516995fdf7ce35d3c3f5
    now:
      git: https://github.com/0x000000000000000000001/purust-now.git
      ref: c4315fec26a6fbd0b9d72156b70c8b80323109d2
    nullable:
      git: https://github.com/0x000000000000000000001/purust-nullable.git
      ref: 770d0980a58c63d2e6fd3f0d9183560b337e22e9
    numbers:
      git: https://github.com/0x000000000000000000001/purust-numbers.git
      ref: ebcedacb607eb81c27c2fbb90f03db3efddb02ca
    ordered-collections:
      git: https://github.com/0x000000000000000000001/purust-ordered-collections.git
      ref: 3c5510bd05f505ca9fac4fd1ea56d37fd5d7714c
    partial:
      git: https://github.com/0x000000000000000000001/purust-partial.git
      ref: b165bbbd7524bb78769c86bd3843da27647350b6
    prelude:
      git: https://github.com/0x000000000000000000001/purust-prelude.git
      ref: 0fb47422b6f192d8aaf7e5fdc9f6095c74e02541
    quickcheck:
      git: https://github.com/0x000000000000000000001/purust-quickcheck.git
      ref: 4cb2675d6512ed455261ba07dab8f2d5de9ae55f
    random:
      git: https://github.com/0x000000000000000000001/purust-random.git
      ref: 0d82e765e9fb7ebe8459b0adda58e011de2db9b8
    record:
      git: https://github.com/0x000000000000000000001/purust-record.git
      ref: 35724eb0868118ca3f749e7b754def7bb2260647
    refs:
      git: https://github.com/0x000000000000000000001/purust-refs.git
      ref: ce64e31e9fbcf2832d92454185b341e1bb54bfca
    run:
      git: https://github.com/0x000000000000000000001/purust-run.git
      ref: a2a9ad3ef244b8e7564f69e065c6e1701a58512e
    spec:
      git: https://github.com/0x000000000000000000001/purust-spec.git
      ref: 6a45523006e8d53d4e73ef5600283e0006be8e41
    spec-discovery:
      git: https://github.com/0x000000000000000000001/purust-spec-discovery.git
      ref: 5a2e0ee578d21885588147a292bb893bf0ff931c
    spec-node:
      git: https://github.com/0x000000000000000000001/purust-spec-node.git
      ref: 2aea9994373ded5ee33b287b6904867aac5fdd29
    st:
      git: https://github.com/0x000000000000000000001/purust-st.git
      ref: 0e2e70421c6be4bccee0c52e21a87dd2197520d4
    strings:
      git: https://github.com/0x000000000000000000001/purust-strings.git
      ref: 8f38161285bb7cfdfe7d75c91fd92510a1e46115
    strings-extra:
      git: https://github.com/0x000000000000000000001/purust-strings-extra.git
      ref: 4dc22eea7377a4437f9f1a44623a073e9cba0ede
    unfoldable:
      git: https://github.com/0x000000000000000000001/purust-unfoldable.git
      ref: e2b2bb1b25069af8872a01a1c9ac09af091aa5a9
    unsafe-coerce:
      git: https://github.com/0x000000000000000000001/purust-unsafe-coerce.git
      ref: 845903eb6c828a521301b20652bad480fea07375
    uuid:
      git: https://github.com/0x000000000000000000001/purust-uuid.git
      ref: 838b2552ef52bec50c8749c027674765372f6598
    variant:
      git: https://github.com/0x000000000000000000001/purust-variant.git
      ref: 221c2045dbbe6881b9d79c7f3fb9e3b218dc89aa
    yoga-json:
      git: https://github.com/0x000000000000000000001/purust-yoga-json.git
      ref: 87ad41bed40d3b3e769472519fb39d97ce6a3bf9
```

</details>

| Package | Repository | Pinned commit |
| --- | --- | --- |
| `aff` | [purust-aff](https://github.com/0x000000000000000000001/purust-aff) | `db9aea0d339e` |
| `argonaut-codecs` | [purust-argonaut-codecs](https://github.com/0x000000000000000000001/purust-argonaut-codecs) | `70af215ac40c` |
| `argonaut-core` | [purust-argonaut-core](https://github.com/0x000000000000000000001/purust-argonaut-core) | `145d00bd743f` |
| `arraybuffer-types` | [purust-arraybuffer-types](https://github.com/0x000000000000000000001/purust-arraybuffer-types) | `1456471072a2` |
| `arrays` | [purust-arrays](https://github.com/0x000000000000000000001/purust-arrays) | `22f2d5583311` |
| `assert` | [purust-assert](https://github.com/0x000000000000000000001/purust-assert) | `fcadd5fffeb6` |
| `avar` | [purust-avar](https://github.com/0x000000000000000000001/purust-avar) | `1735eac18d40` |
| `catenable-lists` | [purust-catenable-lists](https://github.com/0x000000000000000000001/purust-catenable-lists) | `9b0df97a4816` |
| `console` | [purust-console](https://github.com/0x000000000000000000001/purust-console) | `ad20fdf9cb77` |
| `datetime` | [purust-datetime](https://github.com/0x000000000000000000001/purust-datetime) | `0bb77dcba5a0` |
| `effect` | [purust-effect](https://github.com/0x000000000000000000001/purust-effect) | `1fb2526e332e` |
| `enums` | [purust-enums](https://github.com/0x000000000000000000001/purust-enums) | `0cc0ffab6ddc` |
| `exceptions` | [purust-exceptions](https://github.com/0x000000000000000000001/purust-exceptions) | `f22ff109c82e` |
| `exists` | [purust-exists](https://github.com/0x000000000000000000001/purust-exists) | `ae6c6dcf61d7` |
| `foldable-traversable` | [purust-foldable-traversable](https://github.com/0x000000000000000000001/purust-foldable-traversable) | `e626300b0b53` |
| `foreign` | [purust-foreign](https://github.com/0x000000000000000000001/purust-foreign) | `ee314477cb7a` |
| `foreign-object` | [purust-foreign-object](https://github.com/0x000000000000000000001/purust-foreign-object) | `6dfaa000aa75` |
| `free` | [purust-free](https://github.com/0x000000000000000000001/purust-free) | `d012930997ea` |
| `functions` | [purust-functions](https://github.com/0x000000000000000000001/purust-functions) | `9841d43028e1` |
| `integers` | [purust-integers](https://github.com/0x000000000000000000001/purust-integers) | `e723a2c638e9` |
| `js-bigints` | [purust-js-bigints](https://github.com/0x000000000000000000001/purust-js-bigints) | `e524635b6579` |
| `js-date` | [purust-js-date](https://github.com/0x000000000000000000001/purust-js-date) | `f48447dc49e6` |
| `js-promise` | [purust-js-promise](https://github.com/0x000000000000000000001/purust-js-promise) | `85fba41b763b` |
| `js-promise-aff` | [purust-js-promise-aff](https://github.com/0x000000000000000000001/purust-js-promise-aff) | `153bead86d67` |
| `lazy` | [purust-lazy](https://github.com/0x000000000000000000001/purust-lazy) | `7da5399490cc` |
| `node-buffer` | [purust-node-buffer](https://github.com/0x000000000000000000001/purust-node-buffer) | `b6de3a43b2e1` |
| `node-child-process` | [purust-node-child-process](https://github.com/0x000000000000000000001/purust-node-child-process) | `f10df65dfdb5` |
| `node-event-emitter` | [purust-node-event-emitter](https://github.com/0x000000000000000000001/purust-node-event-emitter) | `289a8c6a3885` |
| `node-fs` | [purust-node-fs](https://github.com/0x000000000000000000001/purust-node-fs) | `6e57fa89646c` |
| `node-http` | [purust-node-http](https://github.com/0x000000000000000000001/purust-node-http) | `f61c926e3ae8` |
| `node-net` | [purust-node-net](https://github.com/0x000000000000000000001/purust-node-net) | `2ad563ffa636` |
| `node-os` | [purust-node-os](https://github.com/0x000000000000000000001/purust-node-os) | `6c896a1544aa` |
| `node-path` | [purust-node-path](https://github.com/0x000000000000000000001/purust-node-path) | `6af428c93733` |
| `node-process` | [purust-node-process](https://github.com/0x000000000000000000001/purust-node-process) | `5569da196383` |
| `node-streams` | [purust-node-streams](https://github.com/0x000000000000000000001/purust-node-streams) | `3747481c0d41` |
| `now` | [purust-now](https://github.com/0x000000000000000000001/purust-now) | `c4315fec26a6` |
| `nullable` | [purust-nullable](https://github.com/0x000000000000000000001/purust-nullable) | `770d0980a58c` |
| `numbers` | [purust-numbers](https://github.com/0x000000000000000000001/purust-numbers) | `ebcedacb607e` |
| `ordered-collections` | [purust-ordered-collections](https://github.com/0x000000000000000000001/purust-ordered-collections) | `3c5510bd05f5` |
| `partial` | [purust-partial](https://github.com/0x000000000000000000001/purust-partial) | `b165bbbd7524` |
| `prelude` | [purust-prelude](https://github.com/0x000000000000000000001/purust-prelude) | `0fb47422b6f1` |
| `quickcheck` | [purust-quickcheck](https://github.com/0x000000000000000000001/purust-quickcheck) | `4cb2675d6512` |
| `random` | [purust-random](https://github.com/0x000000000000000000001/purust-random) | `0d82e765e9fb` |
| `record` | [purust-record](https://github.com/0x000000000000000000001/purust-record) | `35724eb08681` |
| `refs` | [purust-refs](https://github.com/0x000000000000000000001/purust-refs) | `ce64e31e9fbc` |
| `run` | [purust-run](https://github.com/0x000000000000000000001/purust-run) | `a2a9ad3ef244` |
| `spec` | [purust-spec](https://github.com/0x000000000000000000001/purust-spec) | `6a45523006e8` |
| `spec-discovery` | [purust-spec-discovery](https://github.com/0x000000000000000000001/purust-spec-discovery) | `5a2e0ee578d2` |
| `spec-node` | [purust-spec-node](https://github.com/0x000000000000000000001/purust-spec-node) | `2aea9994373d` |
| `st` | [purust-st](https://github.com/0x000000000000000000001/purust-st) | `0e2e70421c6b` |
| `strings` | [purust-strings](https://github.com/0x000000000000000000001/purust-strings) | `8f38161285bb` |
| `strings-extra` | [purust-strings-extra](https://github.com/0x000000000000000000001/purust-strings-extra) | `4dc22eea7377` |
| `unfoldable` | [purust-unfoldable](https://github.com/0x000000000000000000001/purust-unfoldable) | `e2b2bb1b2506` |
| `unsafe-coerce` | [purust-unsafe-coerce](https://github.com/0x000000000000000000001/purust-unsafe-coerce) | `845903eb6c82` |
| `uuid` | [purust-uuid](https://github.com/0x000000000000000000001/purust-uuid) | `838b2552ef52` |
| `variant` | [purust-variant](https://github.com/0x000000000000000000001/purust-variant) | `221c2045dbbe` |
| `yoga-json` | [purust-yoga-json](https://github.com/0x000000000000000000001/purust-yoga-json) | `87ad41bed40d` |
<!-- purust:libraries-catalog:end -->

## Contributing or testing library ports

To clone and run tests across the `purust-*` library family against a compiler checkout, see [Development](development.md) and [Testing](testing.md).
