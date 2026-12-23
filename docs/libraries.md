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
Pinned revisions for `v1.1.0` from [`bootstrap-sources.json`](https://github.com/0x000000000000000000001/purust/blob/v1.1.0/bootstrap-sources.json) (57 ports):

<details>
<summary>Copy-pasteable <code>workspace.extraPackages</code> snippet (all 57 ports)</summary>

```yaml
workspace:
  packageSet:
    registry: 77.10.1
  extraPackages:
    aff:
      git: https://github.com/0x000000000000000000001/purust-aff.git
      ref: d48cf6d035c9871392c820f1fea86a934f426df3
    argonaut-codecs:
      git: https://github.com/0x000000000000000000001/purust-argonaut-codecs.git
      ref: be3623c5f59ca8024f18e6fc1e28d8f7e65d6f0d
    argonaut-core:
      git: https://github.com/0x000000000000000000001/purust-argonaut-core.git
      ref: fbe49d99e60f0612550a506aaa35526b95317e3a
    arraybuffer-types:
      git: https://github.com/0x000000000000000000001/purust-arraybuffer-types.git
      ref: 8cedc77cb785e18338b8d1c5c7ba8a874dbe8b6e
    arrays:
      git: https://github.com/0x000000000000000000001/purust-arrays.git
      ref: 11373102c5d5fc15be72b2ef5791b7cea83a387f
    assert:
      git: https://github.com/0x000000000000000000001/purust-assert.git
      ref: 95eeb4f515dcfb42d4794068c196bf499cd1195f
    avar:
      git: https://github.com/0x000000000000000000001/purust-avar.git
      ref: eabd8c7c4a174d7160a18a93c4f0e9b1501ca617
    catenable-lists:
      git: https://github.com/0x000000000000000000001/purust-catenable-lists.git
      ref: e1ed2f2a53d9bedbc06327b2bad87dcc820ec08e
    console:
      git: https://github.com/0x000000000000000000001/purust-console.git
      ref: ae4f0510649d5ff41372a7ec8ff174338a274309
    datetime:
      git: https://github.com/0x000000000000000000001/purust-datetime.git
      ref: 448bd9aa87eb5a0fe7480c72c68dede6a57c6c92
    effect:
      git: https://github.com/0x000000000000000000001/purust-effect.git
      ref: 812e11f6d4e28477e6f1b9df220c549a9f5b1600
    enums:
      git: https://github.com/0x000000000000000000001/purust-enums.git
      ref: 20cf072f15369f194f51461ce67669eca8585688
    exceptions:
      git: https://github.com/0x000000000000000000001/purust-exceptions.git
      ref: 1ebe0fc306e8c0a4fc362cedbdf9e787764e51ad
    exists:
      git: https://github.com/0x000000000000000000001/purust-exists.git
      ref: 8bfa09e9cb44f753060bb2e669f19b213644d759
    foldable-traversable:
      git: https://github.com/0x000000000000000000001/purust-foldable-traversable.git
      ref: e7b5df4ca334515b7868f2dfa280c527540bbdac
    foreign:
      git: https://github.com/0x000000000000000000001/purust-foreign.git
      ref: 22dd19ab31ff60d587627a7e6fe49a462c16377e
    foreign-object:
      git: https://github.com/0x000000000000000000001/purust-foreign-object.git
      ref: ac3dcb63c024513025e90b28e69cc2577429ca10
    free:
      git: https://github.com/0x000000000000000000001/purust-free.git
      ref: 8f03e10b3db20555c0bc5f3493cb9cdeabfd5323
    functions:
      git: https://github.com/0x000000000000000000001/purust-functions.git
      ref: 2e1acf0f2acbb3fa202b6402f6e75ce4cb1b49d9
    integers:
      git: https://github.com/0x000000000000000000001/purust-integers.git
      ref: 74642e3d99669f3a5a5b2e991e47369bdc36f7f2
    js-bigints:
      git: https://github.com/0x000000000000000000001/purust-js-bigints.git
      ref: b645b17aa1bf5d7f6b557446f5a2ea8324cb2014
    js-date:
      git: https://github.com/0x000000000000000000001/purust-js-date.git
      ref: d25f1dcad8acf3523eca160053d9bdd092e62b09
    js-promise:
      git: https://github.com/0x000000000000000000001/purust-js-promise.git
      ref: 87f396dcef8715b5d8a89f6010fdf3f0366b10ac
    js-promise-aff:
      git: https://github.com/0x000000000000000000001/purust-js-promise-aff.git
      ref: 412a74179d64af38dfe1fc8b448605be0e103f1f
    lazy:
      git: https://github.com/0x000000000000000000001/purust-lazy.git
      ref: 7aeaa6100877e4f60671d3509e505fe185eff10b
    node-buffer:
      git: https://github.com/0x000000000000000000001/purust-node-buffer.git
      ref: 4396d3edc87aa81ab3ad31e8aa37ef701dcb4784
    node-child-process:
      git: https://github.com/0x000000000000000000001/purust-node-child-process.git
      ref: 10c3ca29bffa8ddab74f00c36fb9a405291371df
    node-event-emitter:
      git: https://github.com/0x000000000000000000001/purust-node-event-emitter.git
      ref: b760b509b8d7a5e24362e97c26c8754119eda15c
    node-fs:
      git: https://github.com/0x000000000000000000001/purust-node-fs.git
      ref: 8a735733a62bbfc61cc3d479c0ec8cf15773c59c
    node-http:
      git: https://github.com/0x000000000000000000001/purust-node-http.git
      ref: cf4bc9b04358663e34620c687a035e56a1a71f08
    node-net:
      git: https://github.com/0x000000000000000000001/purust-node-net.git
      ref: 287b225404bd292426c03c56446183160fa06a35
    node-os:
      git: https://github.com/0x000000000000000000001/purust-node-os.git
      ref: c67424285a22dd08819eac4a2bcda99b465d22f9
    node-path:
      git: https://github.com/0x000000000000000000001/purust-node-path.git
      ref: bbf101cb719f825abbf124d309f3c492bc406408
    node-process:
      git: https://github.com/0x000000000000000000001/purust-node-process.git
      ref: 6308d61ee61a4622f0ccd2ee12f0bc9e3c657ecc
    node-streams:
      git: https://github.com/0x000000000000000000001/purust-node-streams.git
      ref: 1f740489d9cc92c44b0a6024dcf5990756625077
    now:
      git: https://github.com/0x000000000000000000001/purust-now.git
      ref: 8550d6b034a4f0dc02163ce5e5ca6508590ae639
    nullable:
      git: https://github.com/0x000000000000000000001/purust-nullable.git
      ref: 2d80472410f8b670dd9d2e610bb2868001d9e1a7
    numbers:
      git: https://github.com/0x000000000000000000001/purust-numbers.git
      ref: 18aaf7c0f040a377745ca972c91a19c47a40ae16
    ordered-collections:
      git: https://github.com/0x000000000000000000001/purust-ordered-collections.git
      ref: 52d046dd0dfc8e30c06bf342ac90d31e7f069d04
    partial:
      git: https://github.com/0x000000000000000000001/purust-partial.git
      ref: 9aaadefb8c7ccaca4adc6d5517ed1e3aedf4915d
    prelude:
      git: https://github.com/0x000000000000000000001/purust-prelude.git
      ref: 7371cbf07ad9df2f70a56df1c0d291185cc95d9e
    quickcheck:
      git: https://github.com/0x000000000000000000001/purust-quickcheck.git
      ref: 7f03fdf9b75e0de8868f759221183da527097bee
    random:
      git: https://github.com/0x000000000000000000001/purust-random.git
      ref: 25baf245507583eb3f5bf01a7feb080b33b90452
    record:
      git: https://github.com/0x000000000000000000001/purust-record.git
      ref: d1ed6d37bce8a46bb22f7bb4986ee917edb9fd11
    refs:
      git: https://github.com/0x000000000000000000001/purust-refs.git
      ref: 0374ad7bfc97d41339abbf7d539bbc845f1feaaa
    run:
      git: https://github.com/0x000000000000000000001/purust-run.git
      ref: bc33ec40e67d233630cbb85109be0bfc462fbaa0
    spec:
      git: https://github.com/0x000000000000000000001/purust-spec.git
      ref: 6affda1358a23191efdac07a66c737e0c6b51536
    spec-discovery:
      git: https://github.com/0x000000000000000000001/purust-spec-discovery.git
      ref: 60f50c93f45b20e2b796e67c67b1d39b232227c2
    spec-node:
      git: https://github.com/0x000000000000000000001/purust-spec-node.git
      ref: 5db363bdf9601ce90fcb9e58e8f87cf36fb49c94
    st:
      git: https://github.com/0x000000000000000000001/purust-st.git
      ref: 07bb49be528bc148aed1cbe962bee6bf09531c8c
    strings:
      git: https://github.com/0x000000000000000000001/purust-strings.git
      ref: ce6002fbe4effd6754915ee3d1e597f2fea18392
    strings-extra:
      git: https://github.com/0x000000000000000000001/purust-strings-extra.git
      ref: 5a4acdd4c249a0b85313d640f33d2667f4dd1d34
    unfoldable:
      git: https://github.com/0x000000000000000000001/purust-unfoldable.git
      ref: adfd4689eb98aa559b5522ae91f46e28102cdffe
    unsafe-coerce:
      git: https://github.com/0x000000000000000000001/purust-unsafe-coerce.git
      ref: 3b4339b9bd47a0418c85e3a7fdb0ec8dbdf7cf1a
    uuid:
      git: https://github.com/0x000000000000000000001/purust-uuid.git
      ref: 6f6f7468f0ec9ef0adc58d457a259457848d5810
    variant:
      git: https://github.com/0x000000000000000000001/purust-variant.git
      ref: 4e369ef8c6a8a5a10c0829f3aea01ebc95d93450
    yoga-json:
      git: https://github.com/0x000000000000000000001/purust-yoga-json.git
      ref: 9655787c1f7f9d7033fa489e4092d1077856c675
```

</details>

| Package | Repository | Pinned commit |
| --- | --- | --- |
| `aff` | [purust-aff](https://github.com/0x000000000000000000001/purust-aff) | `d48cf6d035c9` |
| `argonaut-codecs` | [purust-argonaut-codecs](https://github.com/0x000000000000000000001/purust-argonaut-codecs) | `be3623c5f59c` |
| `argonaut-core` | [purust-argonaut-core](https://github.com/0x000000000000000000001/purust-argonaut-core) | `fbe49d99e60f` |
| `arraybuffer-types` | [purust-arraybuffer-types](https://github.com/0x000000000000000000001/purust-arraybuffer-types) | `8cedc77cb785` |
| `arrays` | [purust-arrays](https://github.com/0x000000000000000000001/purust-arrays) | `11373102c5d5` |
| `assert` | [purust-assert](https://github.com/0x000000000000000000001/purust-assert) | `95eeb4f515dc` |
| `avar` | [purust-avar](https://github.com/0x000000000000000000001/purust-avar) | `eabd8c7c4a17` |
| `catenable-lists` | [purust-catenable-lists](https://github.com/0x000000000000000000001/purust-catenable-lists) | `e1ed2f2a53d9` |
| `console` | [purust-console](https://github.com/0x000000000000000000001/purust-console) | `ae4f0510649d` |
| `datetime` | [purust-datetime](https://github.com/0x000000000000000000001/purust-datetime) | `448bd9aa87eb` |
| `effect` | [purust-effect](https://github.com/0x000000000000000000001/purust-effect) | `812e11f6d4e2` |
| `enums` | [purust-enums](https://github.com/0x000000000000000000001/purust-enums) | `20cf072f1536` |
| `exceptions` | [purust-exceptions](https://github.com/0x000000000000000000001/purust-exceptions) | `1ebe0fc306e8` |
| `exists` | [purust-exists](https://github.com/0x000000000000000000001/purust-exists) | `8bfa09e9cb44` |
| `foldable-traversable` | [purust-foldable-traversable](https://github.com/0x000000000000000000001/purust-foldable-traversable) | `e7b5df4ca334` |
| `foreign` | [purust-foreign](https://github.com/0x000000000000000000001/purust-foreign) | `22dd19ab31ff` |
| `foreign-object` | [purust-foreign-object](https://github.com/0x000000000000000000001/purust-foreign-object) | `ac3dcb63c024` |
| `free` | [purust-free](https://github.com/0x000000000000000000001/purust-free) | `8f03e10b3db2` |
| `functions` | [purust-functions](https://github.com/0x000000000000000000001/purust-functions) | `2e1acf0f2acb` |
| `integers` | [purust-integers](https://github.com/0x000000000000000000001/purust-integers) | `74642e3d9966` |
| `js-bigints` | [purust-js-bigints](https://github.com/0x000000000000000000001/purust-js-bigints) | `b645b17aa1bf` |
| `js-date` | [purust-js-date](https://github.com/0x000000000000000000001/purust-js-date) | `d25f1dcad8ac` |
| `js-promise` | [purust-js-promise](https://github.com/0x000000000000000000001/purust-js-promise) | `87f396dcef87` |
| `js-promise-aff` | [purust-js-promise-aff](https://github.com/0x000000000000000000001/purust-js-promise-aff) | `412a74179d64` |
| `lazy` | [purust-lazy](https://github.com/0x000000000000000000001/purust-lazy) | `7aeaa6100877` |
| `node-buffer` | [purust-node-buffer](https://github.com/0x000000000000000000001/purust-node-buffer) | `4396d3edc87a` |
| `node-child-process` | [purust-node-child-process](https://github.com/0x000000000000000000001/purust-node-child-process) | `10c3ca29bffa` |
| `node-event-emitter` | [purust-node-event-emitter](https://github.com/0x000000000000000000001/purust-node-event-emitter) | `b760b509b8d7` |
| `node-fs` | [purust-node-fs](https://github.com/0x000000000000000000001/purust-node-fs) | `8a735733a62b` |
| `node-http` | [purust-node-http](https://github.com/0x000000000000000000001/purust-node-http) | `cf4bc9b04358` |
| `node-net` | [purust-node-net](https://github.com/0x000000000000000000001/purust-node-net) | `287b225404bd` |
| `node-os` | [purust-node-os](https://github.com/0x000000000000000000001/purust-node-os) | `c67424285a22` |
| `node-path` | [purust-node-path](https://github.com/0x000000000000000000001/purust-node-path) | `bbf101cb719f` |
| `node-process` | [purust-node-process](https://github.com/0x000000000000000000001/purust-node-process) | `6308d61ee61a` |
| `node-streams` | [purust-node-streams](https://github.com/0x000000000000000000001/purust-node-streams) | `1f740489d9cc` |
| `now` | [purust-now](https://github.com/0x000000000000000000001/purust-now) | `8550d6b034a4` |
| `nullable` | [purust-nullable](https://github.com/0x000000000000000000001/purust-nullable) | `2d80472410f8` |
| `numbers` | [purust-numbers](https://github.com/0x000000000000000000001/purust-numbers) | `18aaf7c0f040` |
| `ordered-collections` | [purust-ordered-collections](https://github.com/0x000000000000000000001/purust-ordered-collections) | `52d046dd0dfc` |
| `partial` | [purust-partial](https://github.com/0x000000000000000000001/purust-partial) | `9aaadefb8c7c` |
| `prelude` | [purust-prelude](https://github.com/0x000000000000000000001/purust-prelude) | `7371cbf07ad9` |
| `quickcheck` | [purust-quickcheck](https://github.com/0x000000000000000000001/purust-quickcheck) | `7f03fdf9b75e` |
| `random` | [purust-random](https://github.com/0x000000000000000000001/purust-random) | `25baf2455075` |
| `record` | [purust-record](https://github.com/0x000000000000000000001/purust-record) | `d1ed6d37bce8` |
| `refs` | [purust-refs](https://github.com/0x000000000000000000001/purust-refs) | `0374ad7bfc97` |
| `run` | [purust-run](https://github.com/0x000000000000000000001/purust-run) | `bc33ec40e67d` |
| `spec` | [purust-spec](https://github.com/0x000000000000000000001/purust-spec) | `6affda1358a2` |
| `spec-discovery` | [purust-spec-discovery](https://github.com/0x000000000000000000001/purust-spec-discovery) | `60f50c93f45b` |
| `spec-node` | [purust-spec-node](https://github.com/0x000000000000000000001/purust-spec-node) | `5db363bdf960` |
| `st` | [purust-st](https://github.com/0x000000000000000000001/purust-st) | `07bb49be528b` |
| `strings` | [purust-strings](https://github.com/0x000000000000000000001/purust-strings) | `ce6002fbe4ef` |
| `strings-extra` | [purust-strings-extra](https://github.com/0x000000000000000000001/purust-strings-extra) | `5a4acdd4c249` |
| `unfoldable` | [purust-unfoldable](https://github.com/0x000000000000000000001/purust-unfoldable) | `adfd4689eb98` |
| `unsafe-coerce` | [purust-unsafe-coerce](https://github.com/0x000000000000000000001/purust-unsafe-coerce) | `3b4339b9bd47` |
| `uuid` | [purust-uuid](https://github.com/0x000000000000000000001/purust-uuid) | `6f6f7468f0ec` |
| `variant` | [purust-variant](https://github.com/0x000000000000000000001/purust-variant) | `4e369ef8c6a8` |
| `yoga-json` | [purust-yoga-json](https://github.com/0x000000000000000000001/purust-yoga-json) | `9655787c1f7f` |
<!-- purust:libraries-catalog:end -->

## Contributing or testing library ports

To clone and run tests across the `purust-*` library family against a compiler checkout, see [Development](development.md) and [Testing](testing.md).
