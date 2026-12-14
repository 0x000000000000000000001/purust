# Changelog

All notable user-visible changes to `purust` are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

### Added

- **Idiomatic `&mut H`, consuming `H`, and ergonomic `String` / `Array` Rust FFI (`Purust.Ffi.Handles`, `Purust.Ffi.AdaptReturn`)**:
  - Automatic zero-`unsafe` handle wrappers based on per-module usage: read-only `&H` handles remain raw `Rc<H>` / `Arc<H>` (zero overhead); `&mut H` in `Effect` / `EffectFnN` / `EffectFnAff` wraps automatically in `std::cell::RefCell` (sync `Rc`), `std::sync::Mutex` (threaded `Arc` without async borrows), or `tokio::sync::Mutex` (when an `async fn` borrows `&H` / `&mut H`); non-`Clone` handles with both `&mut H` and by-value consumption (or explicit `// purust:consume`) wrap automatically in `Option<H>` with catchable `"already consumed"` errors and pre-`.await` lock release.
  - Non-poisoning sync error guards, deadlock-free same-call `Rc::ptr_eq` / `Arc::ptr_eq` aliasing detection and callback reentrancy handling, `Option<&mut H>` support, 0-arg `Effect Unit` -> `impl Fn()` callbacks, and borrowed `&str` / `&[T]` return adaptation before lock guards drop.
  - Zero-copy `&[i64]` / `&[i32]` / `&[f64]` / `&[Value]` / `Cow<'_, [T]>` slice borrowing, multi-form Rust `String` (`Cow<'_, str>`, `Box<str>`, `Rc<str>`, `Arc<str>`, `impl AsRef<str>`, `impl Into<String>`) and `Array` (`Box<[T]>`, `Rc<[T]>`, `Arc<[T]>`, `impl AsRef<[T]>`, `impl IntoIterator<Item = T>`) signatures, and explicit `compile_error!` diagnostics rejecting `&mut` in pure functions and `&mut [T]` / `&mut Vec<T>` on immutable PureScript `Array` values.

### Performance

- **General compiler and runtime optimization passes (`altbak.pub` 146/146 Stable: `16.27 ms`, `0.66× /C`, `G/C = 1.15×`, `μ/C = 1.64×`, `Q₂/C = 1.36×`, `Q₄/C = 7.67×`, `Q₄/JS = 0.98×`)**:
  - **Scalar-delta TCO record return (`__rec_val` / `UnboxedScalarDelta`)**: self-recursive TCO functions that update scalar fields of a record parameter and return it emit a register-returning scalar-delta companion when callers only read record fields, eliminating heap allocation and unmodified-field copying and drops.
  - **Zero-drop `Value::into_*` and `drop_fast` Copy fast paths**: `std::mem::forget(self)` on `Copy` variants (`Int`, `Number`, `Bool`, `Char`, `Unit`, `Null`) eliminates out-of-line `drop_in_place::<Value>` calls across all unboxings.
  - **Compact flat `(Int, Int)` maps with arbitrary `Value` payloads (`__PurustPairMap::FlatVal`)**: extends flat sorted SoA `(i32, i32)` maps to general `Value` payloads up to 128 entries with unified single-call-site `#[inline(always)]` `alter_in_place_opt`, `std::mem::forget` placeholder writeback, and transparent promotion to `__PurustCowBTree`.
  - **Alpha-equivalent PBO-inlined `Map.foldr` values lowering**: lowers inlined `Data.Array.fromFoldable` over `Map` directly to `__purust_map_values_to_array`.
  - **Loop-invariant `Foreign.Object` lock hoisting, `SmallStr` / `InlineStrArray`, `CowMapMinMax`, nullary ADT singleton sharing, and generalized Rc/Arc regression tests** (`tests/codegen/optimizer-passes-rc-arc.mjs`), with 0 Spago warnings across all 147 modules.

## [1.0.0] - 2026-12-09

First official stable release of `purust`, the autonomous PureScript-to-Rust AOT compiler.

### Added

- **Full 146/146 Stable `altbak.pub` benchmark suite (all 5 Rust columns)**:
  all 146 benchmarks (14 core + 129 library & algorithmic macro benchmarks + 3
  diagnostics) run with exact oracle validation (**146/146 Stable**, 0 WIP):
  **`16.34 ms`** total (**`0.66×` vs C `-O3`**, **`0.051×` vs `purs` JS** /
  **19.6× faster**, `G/JS = 0.025×`, `Q₂/JS = 0.028×`, `G/C = 1.76×`,
  `Q₂/C = 1.58×`), #1 overall ahead of `gopurs` (`23.61 ms`) and `C -O3`
  (`24.69 ms`).
- **Idiomatic Rust FFI & `purust_core` FFI primitives**
  ([`docs/ffi-idiomatic.md`](docs/ffi-idiomatic.md)): write plain `pub fn`,
  `pub async fn`, `pub const`, polymorphic generics (`<T: Clone>`, `<A, B>`),
  `Tuple` (`(A, B)` ↔ `Data.Tuple.Tuple`), `Result<T, E>`, `Option<T>` (`Maybe` /
  `Nullable`), `Vec<T>` / `&[T]`, UTF-8 `&str` / `String` (with `RawString`
  lossless UTF-16 opt-out), local structs for closed records, opaque handles,
  `impl Fn` callbacks, `r#<kw>` / `// purust:export` / `#[purust(name = "...")]`
  keyword exports, and compile-time `compile_error!` arity diagnostics, with
  zero module prefixes or manual `Effect`/`EffectFnAff` boilerplate, while
  remaining 100% backwards-compatible with legacy prefixed `.rs` files. Adds
  `purust_core::Error` (`PurustExceptionError`), `try_catch`, `CancelToken`,
  `purust_core::aff` (`from_future_with`, `from_sync_with`, `from_callback`,
  `spawn_background`, `run_on_microtask`), and `Value` record/UTF-8 helpers.
- **3-layer CI `altbak.pub` compile-time & runtime guardrail**
  (`tools/ci-benchmark-guard.mjs`, `tools/ci-benchmark-baseline.json`,
  `--profile-build`, `.github/workflows/ci.yml`): blocks regressions on module
  completeness, rewrite-limit warnings, incremental mtime preservation, emitted
  Rust code size, structural codegen sentinels, 143/143 exact oracles, compile
  time ceilings, same-runner C11 `-O3` macro-40 ratio, and calibrated 143-case
  runtime.
- **Automated multi-platform release pipeline** (`.github/workflows/release.yml`,
  `tools/release-smoke.mjs`, `tools/sync-docs.mjs`, `docs/release.md`): builds
  checksummed native binaries for `linux-amd64`, `linux-arm64`, and
  `darwin-arm64` with build provenance attestations.
- **Maintainable modular compiler architecture & convention checker**
  (`tools/check-conventions.mjs`, `docs/conventions.md`): decomposed
  `CodeGen.purs` (`39,137 -> 666` lines across acyclic `Purust.CodeGen.*` and
  `Purust.CodeGen.Expr.*` layers), `MapIntrinsics.purs` (`4,006 -> 348` lines
  + `Purust.MapIntrinsics.*`), `IdiomaticFfi.purs` (`Purust.Ffi.*`), and
  `Main.purs` (`Main.Init`) with verified 598/598 byte-for-byte `AppAll` parity
  and zero performance loss.
- **Automatic concurrency selection (`Purust.Threading.detectThreadedReason`)**:
  automatically switches from zero-atomic single-threaded `Rc` to multi-threaded
  `Arc` + Tokio whenever `Effect.Aff`, `Effect.AVar`, async Node I/O, or
  async/threaded Rust FFI (`pub async fn`, `CancelToken`, `purust_core::aff`,
  `tokio::`, `thread::spawn`, `rayon::`) is reachable from `--main`, removing
  the need for manual concurrency flags in everyday usage (`--threaded` /
  `--single-threaded` remain accepted as internal overrides).
- **Project scaffolding (`purust init [dir] [--force]`)**: generates a runnable
  zero-dependency PureScript + idiomatic Rust starter project (`spago.yaml`,
  `src/Main.purs`, `src/Main.rs`, `.gitignore`).
- **One-command Cargo builds**: `-o <path>` / `--bin <path>` compiles the
  emitted Rust workspace with Cargo and atomically installs the executable;
  `--build` compiles to `<output>/app`.
- **Build profiles**: `--dev` (fast unoptimized Cargo dev profile) and
  `--release` (default, `opt-level = 3`, `lto = "thin"`, `debug = false`).
- **Foreground watch mode (`--watch`)**: watches `.purs`, `.rs`,
  `.rs.cargo.json`, `spago.yaml`, and `spago.lock` and triggers incremental
  rebuilds on change.
- **Verbosity & CLI ergonomics**: `-v` / `-V` / `--version`, `-q` / `--quiet`,
  `--verbose`, `--profile-build`, `--rewrite-limit <n>`, `--ffi` alias,
  auto-enabling test sources when `--main Test` / `--main Test.*` is passed,
  and automatic launcher fallback (`bin/purust` -> `bin/purust.js`) when
  `bin/purust-native` is absent.
- **Reachable `--main` module pruning**: skips emitting modules unreachable from
  `--main` (automatically disabled when `Test.Spec.Discovery` is reachable or
  `PURUST_NO_PRUNE=1` is set).
- **Incremental Cargo mtime preservation**: avoids rewriting unchanged `.rs` /
  `Cargo.toml` files so `cargo build` skips recompiling untouched crates.
- **Installer & pinned bootstrap manifest**: `install.sh`,
  `bootstrap-sources.json`, and `tools/bootstrap-checksums.mjs`.
- **Documentation, examples, and verification suites**: full user & internals
  documentation under `docs/`, runnable `examples/hello-world` and idiomatic
  `examples/hello-ffi`, `tools/check-docs.mjs`, `tools/check-conventions.mjs`,
  `tools/check-package.mjs`, `tests/cli.mjs`, `tests/launcher.mjs`,
  `tests/embed-runtime.mjs`, and `.github/workflows/{ci,release}.yml`.

### Fixed

- **Saturated and over-saturated polymorphic calls**: properly unboxes/reboxes
  return values at monomorphic call sites (`CodeGen.purs`).
- **32-bit PureScript `Int` arithmetic and bitwise semantics**: exact 32-bit
  signed wrapping (`add`, `sub`, `negate`, `bitnot`, `and`, `or`, `xor`, `shl`,
  `shr`, `zshr`), out-of-range `LitInt` normalization, and IEEE-754 `(a * b) | 0`
  multiplication (`purust_core::int_mul`), fixing `ZeroFillShiftRight.purs`.
- **Opaque type synonyms**: recognized opaque foreign type synonyms during data
  layout analysis, fixing upstream fixture `4200.purs` (bringing upstream
  passing fixtures to 356/356).
- **Post-PBO synthesized record shapes**: collect synthesized `LitRecord` shapes
  from optimized backend modules without altering existing CoreFn field order
  (fixing `purust-spec*` `Record_helpUsage`).
- **Local recursive effect capture (`directSelfCallsOnly`)**: prevented
  local `fn` lowering across `isEffectNode` boundaries (`purust-random`).
- **Spago lockfile dependency objects**: handled object-shaped `dependencies`
  entries in `spago.lock` (`SpagoSources.purs`).
- **Native UTF-16 lone surrogate decoding**: added WTF-8 surrogate decoding in
  `src/Purust/Utf16.go` (`purust-strings`).
- **`inferTypeExpr` `TypeApp` stripping**: matched `codegenExpr_`'s `stripTyped`
  on `Syn.TypeApp` inside `Typed` wrappers (`purust-effect`).
- **Embedded runtime sync**: `tools/embed-native-runtime.mjs` now synchronizes
  both `.rs` and `.go` embedded runtime sources (`RecordFields`, `NativeArrays`,
  `ModuleValues`).
- **Superclass thunk ABI parity**: normalized `mu` superclass thunk argument
  types to empty record `{}` matching typed `purs` TAST output.
- **Threaded `perceus_ptr` unit tests**: expanded `runtime/perceus_ptr` tests
  across single-threaded `Rc` and `--features threaded` `Arc` modes.

### Performance

- **35.4× faster `AppAll` (103 in-process benchmarks)**: reduced total execution
  time from `108.37 ms` (initial unblocked baseline) to `49.92 ms` (pass 1) to
  `15.29 ms` to `8.10 ms` to `3.79 ms` to **`3.06 ms`** (`0.55×` vs C `-O3`
  `5.52 ms`, faster than `gopurs`'s `3.36 ms`), bringing the full 106-benchmark
  total down to **`18.58 ms`** (`0.074×` vs `purs` JS, **`0.80×` vs C `-O3`**,
  **106/106 Stable**, 0 WIP).
- **General optimization campaign (106/106 Stable convergence)**:
  - **Scalar loop specialization & arithmetic**: invariant record-field hoisting,
    TCO scalarized record parameters, and fast unsigned 32-bit `OpMod` (`u32 % u32`).
  - **JSON & record key infrastructure**: inline SSO `FieldKey::Inline` (<= 22 B)
    + `PurustFxHasher`, direct UTF-8 slice parsing and specialized `Json`
    decoding (`JSON to Typed AST`: `11.68 -> 8.35 ms`, `0.79× /C`;
    `JSON Decoding`: `0.98 -> 0.76 ms`).
  - **Unboxed returns, higher-order specialization, and `StateT` fusion**:
    `UnboxedRetKind` (`Tuple`, `Either`, `Either Tuple`, `Record`), `&Rc<T>`
    borrow convention, `__ho` monomorphization, single-use `Branch`-of-`Abs`
    pushing, single-use `Tuple`-of-partial-call unboxing, and direct `StateT`
    `traversableArray.traverse` lowering (`ast/traverse-state-2000`:
    `205.01 -> 58.31 μs`; `parser/combinator-expr-100`: `92.19 -> 25.70 μs`;
    `State Monad`: `9.23 -> 1.25 μs`; `Church Numerals`: `111.81 -> 0.025 μs`).
  - **Linear & flat collections + list deforestation**: two-mode dense/sparse
    `__PurustIntSet`, general `__PurustLinearIntMap<'a>` + borrowed guard paths,
    `FlatStrIntBorrowedHashMap`, `FlatTupleBorrowedIntHashMap`, `FlatForeignObject`,
    `Endo` & `RevAccListBuilder` deforestation, `StackListParam`, and 0-alloc
    in-place `Rc::get_mut` TRMC `List` filter loops (`list/sort-guard-struct-1000`:
    `200.00 -> 55.10 μs`; `graph/bfs-topo-500`: `49.49 -> 35.90 μs`;
    `Prime Sieve`: `36.12 -> 11.81 μs`; `set/ops-1000`: `26.28 -> 6.39 μs`;
    `foreign-object/fromFoldable-1000`: `22.99 -> 6.79 μs`).
  - **Shadowing & `UnboxedEither` correctness fixes**: unified `shadowReuseVars`
    across `Abs` / `EffectBind`, cleared `targetUnboxedRet` inside
    `emitBorrowedAdt` / `LitRecord` / `LetRec`, and handled `unboxedVars`
    directly in `strOrdOperand`.
- **General IR & codegen specialization passes (Waves 1–4F + `mu` parity)**:
  - Compact 24-byte `Value` layout, zero-clone existential ADT borrows
    (`unwrap_class::<T>()`), `alwaysDiverges` `!` coercion, and borrowed `&str`
    / `&ADT` calling conventions (`__sborrow`, `__aborrow`).
  - `Purust.EndoWorkers` & CPS defunctionalization (`tryEmitCpsDefunc`):
    specialized strict endomorphism & CPS loops (`pure/ackermann-cps-3-3`:
    `25.38 -> 1.36 μs`, `typeclass/polymorphic-dispatch-10000`:
    `209.61 -> 13.87 μs`).
  - Flat collection lowering (`FlatIntSet`, `FlatStrHashMap`, `FlatTupleHashMap`,
    `FlatSortedMap`) including `Data.List.foldl` over `Data.Map.Internal.keys/values`
    (`set/ops-1000`: `140.97 -> 26.28 μs`, `map/string-keys-1000`:
    `156.42 -> 39.10 μs`).
  - Fused `Option`/`Maybe` branches (`emitFusedOptBranch`, `emitFusedUnconsBranch`,
    `emitFusedRegexMatchLenBranch` matching both `Data.Array.head` and
    `Data.Array.indexImpl`, `string/regex-tokenize-1k`: `90.07 -> 9.51 μs`,
    `0.10× /C`), single-use `Data.Lazy.defer` fusion (`lazy/chain-100`:
    `187.99 -> 24.71 μs`), zero-arity self-recursive `Effect` TCO workers
    (`tryCurriedEffectWorker` with `extraCount >= 0`), and `s.chars().count()`
    SWAR UTF-16 code-unit counting.
  - Compiler scalability fixes: eliminated exponential blowups in class
    dictionary `LitRecord` codegen (`purust-prelude` `Test.Data.Generic.Rep`
    from >13 min to `5.0 s`) and `inlineJoinThunk` / `inlineCtorBranchLet`
    (`BigFunction.purs` 12 MB CoreFn passes cleanly).
- **General IR & codegen specialization passes (Phases 1–6)**:
  - `Purust.BalancedLoop`: Perceus-safe mutable balancing loop lowering for
    recursive balanced-tree updates (`Red-Black Tree 100k`: `8.19 ms -> 1.51 ms`).
  - `Purust.MapIntrinsics`: native AVL `Data.Map.Internal` & `Data.Set`
    operations (`unionWith`, `intersection`, `difference`, `delete`,
    `fromFoldable`) with in-place Perceus reuse and borrowed-key call sites.
  - `Purust.ListIntrinsics`: specialized list pipelines (`sort`, `groupBy`,
    stream-fused `map`/`filter` chains into `foldl` & `zip`) and `LetRec`
    Perceus `Cons` reuse (`loopBodyAlive`).
  - `Purust.GenericFusion`: direct `Data.Generic.Rep` `Eq`/`Ord`/`Show` fusion.
  - `Purust.StateIdentityOps` & transformer lowering: specialized
    `StateT s Identity`, curried `Effect` worker lifting (`tryCurriedEffectWorker`),
    branch-eta lifting (`tryBranchEtaLift`), record scalar replacement in
    `TailRec` loops, and zero-clone borrowed ADT tag/field accessors
    (`emitBorrowedAdt`).
  - Inline `Array`/`Unfoldable`/`Record.Builder`/`Show` lowering, `i32` TCO
    loops (`Tail Call Optimization`: `75.58 -> 15.91 μs`, `0.49× /C`), cold
    unwrap slow paths (`#[cold] #[inline(never)]`), and `#[inline]` hints on
    small/higher-order non-recursive functions.
  - Fast-path `Effect.Exception` (`thread_local` error slot avoiding stack
    unwinding on `throwException`/`catchException`: `812.45 -> 6.35 μs`,
    `0.20× /C`), Perceus `std::mem::replace` move-out in `Effect.Ref`/`STRef`
    `modify*`, cursor-based JSON decoding (`JSON Decoding`: `1.09 -> 0.99 ms`,
    `JSON to Typed AST`: `11.95 -> 11.43 ms`), and optimized String/Regex/Lazy/
    Foreign.Object/Number FFI (`Array Indexing`: `8.64 -> 6.34 ms`, `0.96× /C`).
- **Zero-allocation `ST`, `Effect.Ref`, `TailRec`, and `Array` fast paths**:
  - Lock-free `perceus_ptr::CellLock<T>` (`UnsafeCell` in local `Rc` mode),
    inline `ST.run`, `Effect.Ref`/`ST`/`Data.Array.ST` `*_now`/`*_inline` calls,
    direct `TailRecEffect`/`TailRecEither`/`TailRecMaybe` loop lowering,
    `IntItems::Ints` unboxed `Array` `traverse`/`foldM`/`foldl`/`sort`/`unzip`/
    `enumFromTo`, and zero-allocation `_bview(&[Value])` slice hoisting for
    boxed arrays (`ArrayIndexing`: `0.0 B/access`).
- **String, closure, and dictionary fast paths**:
  - Flattened `OpStringAppend` chains, zero-allocation `&str` `OpStringOrd`,
    thread-local `OnceCell` caching for pure dictionary constructors, and
    direct `FuncN::Static` / `Value::FuncM` currying without double closures.
- **Typed JSON AST cursor & lexical usage optimization**:
  - Zero-copy `PurustJsonCursor` (`as_str_cow`, `as_i64`, single-pass
    `for_each_field`), shared `DecodeCtx` singletons & `Value::ClassShared`,
    and borrowed-slice + `Vec<u64>` bitset lexical `Usage` traversal
    (`JSON to Typed AST`: `17.84 ms -> 11.95 ms`, faster than `gopurs`;
    `JSON Decoding`: `1.13 ms -> 1.09 ms`).
- **Bounded join-point inlining (`inlineableDupJoinBody`)**: prevents
  exponential code blowup on nested multi-use join points (such as
  `PureScript.CST.Range`) while preserving single-use and flat join inlining.
- **Direct strictly-typed `__purust_fn` companions for top-level `FnN` bindings**:
  eliminates boxing, `unwrap_class_shared`, and `unwrap_funcN` overhead on hot
  uncurried functions such as `Data.Map.Internal` (3.8× speedup on
  `map/union-with-asymmetric-2000`, 3.3× on `set/ops-1000`, 3.0× on
  `map/composite-key-1000`).
- **Inline `Effect`/`ST` execution**: execute `Branch` arms, `PrimEffect`, and
  `Effect.Ref`/`STRef` `*_now` calls directly inside `EffectBind` blocks; hoist
  `unwrap_func1()` outside `while`/`untilE` loops; avoid redundant `Rc` wrapper
  closures on `Any` arguments and dynamic callees.
- **Cached value-enum boxing (`__purust_box`) and owned `Value::into_string`**:
  thread-local cached `Value` arrays for nullary value enums (`Ordering`, etc.)
  and move-based string unboxing without extra clones.
- **Indexed `RecordFields`**: lazy `HashMap` index (`>= 16` keys), O(1)
  `len()` / `Foreign.Object.size`, and fast non-numeric `entries()`.
- **Dead `LetRec` thunk elimination**: skip allocating recursive thunks when
  direct self-calls never reference the thunk handle.
- **Restored `decodeRecord` schema directive**: unlocked specialized typed JSON
  record decoding (`JsonDecoding`: `1.13 ms`, `8.2×` faster than `purs` JS).

## [0.1.0] - 2026-10-01

### Added

- Initial PureScript-to-Rust AOT compiler using typed CoreFn (`tcorefn`),
  embedded `mu`, and `purescript-backend-optimizer`.
- Standalone Cargo workspace generation with single-threaded (`Rc`) and
  multi-threaded (`--threaded`, `Arc` / Tokio) modes, Perceus-inspired in-place
  ADT reuse, and UTF-16 PureScript `String` / `Char` semantics.
