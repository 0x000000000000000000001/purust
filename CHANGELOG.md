# Changelog

All notable user-visible changes to `purust` are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

## [1.6.2] - 2026-12-31

### Fixed

- **Bounded process-sticky promotions and Loom compatibility (`runtime/perceus_ptr/src/threaded.rs`)**:
  - Raised `CROSS_STICKY_HITS` from `1` to `8` and added a global atomic promotion cap (`STICKY_PROMOTIONS`, default `8_192`, configurable via `PURUST_STICKY_MAX_PROMOTIONS`) in `perceus_ptr/src/threaded.rs` so multi-threaded batch binaries keep transient pipeline allocations reclaimable and stay within their default RAM budget.
  - Fixed `is_process_sticky()` under `#[cfg(loom)]` so Loom concurrency checks compile cleanly.
- **`--single-threaded` FFI pruning hardening (`Purust.Threading`, `Purust.Threading.Reachability`, `Purust.Cache.Driver`, `Purust.EmitModule`)**:
  - Added `pruneFfiForSingleThreadedKeeping` and `computeSingleThreadedKeepByMod` so reachable foreign exports and helpers are preserved instead of stubbed with `unimplemented!()`, retained safe trait `use` imports (preventing `E0599` errors), and hashed kept FFI sets into `globalLayoutHash` (`tests/codegen/threading-autodetect.mjs`).

### Performance

- **Linear-time prepare/reachability and caller-only Release `fast_path` (`Purust.Cache.Driver`, `Purust.Threading.Reachability`, `Purust.Opt.Monomorphization`)**:
  - Eliminated `O(N^2)` prepare and reachability bottlenecks across `computeValueReachability`, `transitiveDepOwners`, and `collectReachablePre`, removed the duplicate reachability pass, split `RecordLayoutKinds`, optimized monomorphization, and enabled caller-only Release `fast_path` compilation, cutting Release incremental and cold compilation latency on large workspaces.
  - Added regression coverage in `tests/codegen/prepare-linear-and-fast-path.mjs` and `tests/codegen/threading-autodetect.mjs`.
- **Native `Data.Map.Internal` dictionary overrides and stack-frame hygiene (`Purust.CodeGen.Bindings`, `Purust.MapIntrinsics.CowMaps`, `Purust.MapIntrinsics.StrBTree`, `Purust.CodeGen.Expr.LetRecGroup`)**:
  - Wired native `Data.Map.Internal` dictionary overrides (`functorMap`, `functorWithIndexMap`, `foldableMap`, `foldableWithIndexMap`) via `MapIntrinsics.overrideMapValueBinding` so `map`, `foldl`, `foldr`, and `foldMap` execute natively without falling back to AVL traversal.
  - Outlined B-tree root leaf and internal constructors with `#[cold] #[inline(never)]` in `CowMaps` and `StrBTree`, and gated `#[inline]` in `LetRecGroup` on `hasSelfTail` for stack-frame hygiene (`tests/codegen/map-dict-overrides-and-stack-hygiene.mjs`).

### CI & Quality

- Refreshed `tools/ci-benchmark-baseline.json` and extended `tools/ci-benchmark-guard.mjs` (with unit coverage in `tools/ci/benchmark-guard.test.mjs`) to verify cold/warm `prepare_ms` budgets and native Release `fast_path` incremental compilation.

## [1.6.1] - 2026-12-30

### Fixed

- **ST/StringBuilder `LetBorrow` gating and self-TCO ADT borrow safety (`Purust.CodeGen.Expr.LetBorrow`)**:
  - Gated zero-clone array-element ADT borrows on active ST/StringBuilder worker targets so mixed fast (`__st`) and fallback (`__eff_rb`) call paths never pass `&T` to an owned `Rc<T>`/`Arc<T>` callee (fixing `E0308` regressions in `ST.for` writers).
  - Allowed borrowed ADT bindings to feed self-TCO `borrowedAdtVars` parameters without triggering `E0597` borrow-lifetime errors.
- **ST loop slice rebinding, byte-worker group closure, and `Data_Array_ST_length_ref_now` guard**:
  - Rebound `intSTArrVars.vecVar` to the 0-based hoisted `&mut [i32]` slice in `EmitLoops` and `EmitCountedLoop` so fallback peeks do not conflict with active mutable slice borrows (`E0502`).
  - Added a greatest-fixpoint closure (`Purust.CodeGen.Array.STByteSafe.resolveGroupByteWorkers`) and strict `STArrInt` callee matching in `STWorkerAnalysis` so callers only emit `__stb` calls when sibling callees also emit byte workers.
  - Guarded the `Data_Array_ST_length_ref_now` fallback shim in `EmitModule` on `Data_Array_ST_length_now` availability.
- **Native `Data.Float32.Float32` type rendering parity (`src/Purust/CodeGen/TypeRepr.rs`)**:
  - Mapped `Data_Float32::Float32` to `f32` in the native Rust FFI renderer `purust_codegen_render_adt` (matching `Purust.CodeGen.TypeRepr.Render`), taking precedence over `$opaque$Float32` from `foreign import data Float32 :: Type`, with differential native parity coverage (`tests/codegen/float32-type-render-native.mjs`).

### Performance

- **Optimized `PursString` word-load and clone paths**:
  - Improved `PursString` header word loads and inline/shared clone paths while maintaining Miri strict-provenance cleanliness, recovering ~3.8% runtime on string-heavy workloads.

### CI & Quality

- Deployed 100% README-driven `polypurs` CI coverage across 5 matrix shards (`core-extra+extended`, `scaling`, `rewrites-0/3`, `rewrites-1/3`, `rewrites-2/3`) and integrated the universal C11 probe calibrator with conditional paired interleaved ABBA escalation in `tools/ci-benchmark-guard.mjs`.

## [1.6.0] - 2026-12-30

### Added

- **Whole-program `Purlog.Demand` reachability and post-PBO pruning (`Purust.Analysis.PurlogDemand`, `Purust.Cache.PostPbo`)**:
  - Added whole-program release declaration reachability and export demand solving
    powered by `purlog` (`Purlog.Demand.solveDemand`) and the shared PBO
    `PostPboDemand` pass, with FFI-precise pruning and wake-up regression coverage
    (`tests/codegen/purlog-post-pbo-demand.mjs`).
- **Unboxed `pub enum` fields (`Purust.CodeGen.EnumFields`) and `PursString` `NonZeroU8` niche**:
  - Unboxed `Maybe T` (`Option<T>` with null-pointer niche for ADTs and boxed
    `Record_*`, scalar/`ValueEnum` options, and size-monotonic wide `Option<T>`
    budget), inline `Copy` `Record_*`, `PerceusPtr<Record_*>`, and boxed `Array`
    fields (`Option<PerceusPtr<Vec<Value>>>`) inside eligible `pub enum`
    definitions, with FFI-referenced enum guards and multi-type Release/dev/threaded
    regression coverage (`tests/codegen/enum-unboxed-fields.mjs`).
  - Added a `NonZeroU8` tag niche to `PursString` so `size_of::<Option<PursString>>() == 16`
    while preserving 16-byte size, 8-byte alignment, and pointer provenance.
  - Recognized parametrically polymorphic stdlib opaque types (`Fn*`, `EffectFn*`,
    `STFn*`, `NonEmptyArray`, `Lazy`, `Ref`, `Nullable`, `Aff`) in `RecordLayouts`
    so records flowing through them are not falsely blocked as foreign.
- **Interactive browser Playground links**:
  - Added live browser Playground links to `README.md` for inspecting generated
    Rust directly in a Web Worker with zero installation.

### Fixed

- **TCO `Fail` branch lattice (`Purust.CodeGen.Ir.Analysis`)**:
  - Handled `Fail` branches properly in the `continuesLoop` 3-state lattice so
    tail-call optimization preserves reachability across partial-match fallbacks.
- **Unboxed enum field borrowing in `Eq` and `__aborrow` chains**:
  - Handled `EnumFieldMaybe` (`Option<T>`) directly in local `Eq` `borrowChain`
    and `__aborrow` TCO chains and guarded `GetCtorField` borrowing across
    `AppPreludeEmit`, `AppBorrowArgs`, `EmitStateTraverse`, `ForkJoinRec`, and
    `EmitStringChain` (`tests/codegen/enum-unboxed-fields.mjs`).
- **Unboxed tuple borrowing, `UnboxedRightTupleUnpacked`, and fold batch-set ordering**:
  - Targeted the live unpacked tuple binding (`__purust_ut_*`) for
    `UnboxedRightTupleUnpacked` across reboxing, conversion, captures, and
    direct zero-clone array/string field borrows (`tests/codegen/unboxed-either-tuple-branch.mjs`).
  - Ordered fold batch-set inserts before scalar assignments and borrowed
    unboxed tuple/ADT properties safely (`tests/codegen/fold-rec-batch-set-insert-order.mjs`,
    `tests/codegen/unboxed-tuple-prop-vborrow.mjs`).

### Dependencies

- Pinned `purescript-backend-optimizer` (`768aad6ea2a9`, including shared
  `PostPboDemand`, `Purlog.Iteration` 0-CFA constant-argument specialization, and
  algebraic/branch-fusion passes) and `purlog` (`ab8023cc7a83`) in
  `bootstrap-sources.json`, `flake.nix`, and `flake.lock`.

## [1.5.0] - 2026-12-29

### Added

- **Multi-parameter value borrowing (`__pborrow` / `__vborrow`) and zero-clone array/record/ADT borrowing**:
  - Extended `ValBorrowFns` and `AppBorrowArgs` to support multi-parameter
    `__pborrow` / `__vborrow` companions, borrowing `GetCtorField` and closed-record
    fields directly at `__vborrow` call sites and preserving `Array` element types
    through `GetProp`.
  - Added zero-clone array-element record and ADT borrowing, `GetCtorField` array
    borrowing, `FieldPerceus` zero-boxing reads, and boxed slice fast paths.
- **`PurustSTByteGuard`, `PurustCpBuilder`, compact `ByteArray`, and `STStringBuilder` fusion**:
  - Added `PurustSTByteGuard` with `try_reserve` for tailrec `STArray` preallocation,
    bulk byte copy/fill, compact `ByteArray` fast paths, `PurustCpBuilder` for
    unboxed code point building, mutual/cross-function `STStringBuilder` lowering,
    and `ST.run` `__sl` slice forwarding.
  - Lowered `Data.Array.ST.Partial` `peek`/`poke` and scalarized `Boolean`,
    `Number`, and `Char` `STRef`s alongside sibling `STRef` scalarization.
- **Value-level FFI threading reachability and single-threaded FFI pruning**:
  - Added `analyzeFfiSummary` and `pruneFfiForSingleThreaded` in Rust FFI codegen
    (`Threading`) to prune unused threaded FFI paths and eliminate spurious
    `--threaded` activation when only single-threaded values are reachable.
- **Loom concurrency verification for `perceus_ptr` (`loom_tests`)**:
  - Reconciled all 14 Miri/Loom safety fixes in `perceus_ptr` and added dedicated
    `loom_tests` covering concurrent reference count transitions and phase arena
    lifecycles.

### Changed

- **Runtime, string, map, and numeric throughput**:
  - Upgraded `StrBTree` to a 4-8 branching layout with faster search/insert_shared,
    outlined map lookup, `ArrayItems::Boxed` fast paths + fold, and `Cow`-free
    `with_utf8_ref` FFI bridges.
  - Added fast Ryu `d2s` pointer float formatting, `O(1)` `PursString::char_at_cu`
    and `is_ascii_fast` paths, unboxed `CodePoints` / `joinWith` intrinsics,
    24-byte `cmp_str_fast`, SSO `Value::clone` fast path, inline `ClassShared`
    clone, and `128 MiB` process arena cap with `CROSS_STICKY_HITS = 1` and
    32-bit Fibonacci `tid` hash on macOS.
  - Added `EffBorrow`, SWAR/bitopt BCE, Strategy U/D `while` BCE, general slice
    BCE, `PairTree` boxing, `RecordVTable` field IDs, PGO-inlinable branch
    outlines, and `--ffi` override precedence.
- **Documentation**:
  - Clarified in `README.md` that `--dev` trades runtime speed for fast debug
    builds (skipping cross-module optimizations, monomorphization, and `-O3`/LTO)
    while default release mode should be used for production and benchmarks.

### Fixed

- **Codegen and AutoPar correctness fixes**:
  - Expanded `localDirectFns` captures and borrowed outer capture cloning
    (`closureCloneOutsideExpr`) across `AutoPar` (`emitPartialMap`,
    `ParAffPureMap`), `ParParallel` fork-join/collections, `EmitUnfold`, and
    `EmitFoldMapBatch`, fixing `E0425` when `AutoPar` generated `__pmap_cap_*`
    for lifted local helper functions (`tests/codegen/auto-par-partial-local-fn.mjs`).
  - Fixed `ValBorrowFns` exported consumed-reuse tracking, kept local `__vborrow`
    companions for exported non-primitive functions, guarded `skipOwnedArg` on
    `tcoLoopParams`, and excluded `exportedPborrowFns` from non-dyn higher-order
    companions.
  - Alpha-renamed `Abs` and `LetRec` binders when inlining local helpers,
    synced cross-module `StringInto` ABI, guarded `borrowedRefValVars` ADT
    aliases, and fixed `FieldBoxedArray` closed-record array indexing.
  - Fixed `EffBorrow` top-level recursive self-calls, rejected borrowing variables
    captured by non-inlined effect closures, cleared `targetStrOut` in `boxCtx`
    inside `ST.run`, fixed `StringInto` `valBorrow` in `FoldMap`,
    `IntItemsRef::Bytes` in GPU, `joinWith` borrow liveness, `Func::identity_addr`,
    `E0308` scalar ref leaves, `E0382`/`E0425`/`E0599`/`E0600` edge cases, and
    `NaN` `Ord Number` ordering.
- **Sibling library semantic and performance updates**:
  - `purescript-backend-optimizer`: preserved `GetCtorField` deref inlining for
    Perceus reuse and avoided duplicating multi-use deref/index accessors in
    `shouldInlineLet`.
  - `purust-integers`: matched 32-bit PureScript semantics for `quot`/`rem`
    including zero and `MIN_INT`.
  - `purust-numbers`: matched ECMAScript IEEE-754 semantics for `round`, `min`,
    `max`, `pow`, and `sign`.
  - `purust-node-process`: routed `process` exit events through the
    `purust_core::microtasks` exit hook.
  - `purust-prelude`, `purust-foldable-traversable`, `purust-node-buffer`:
    added `boxed_array_slice_now` and compact `ByteArray`/`IntArray` fast paths.

### Dependencies

- Pinned updated revisions in `bootstrap-sources.json`:
  `purescript-backend-optimizer` (`726978082a10`), `polypurs` (`8c071b0715ff`),
  `purust-foldable-traversable` (`21019b5d9742`), `purust-integers` (`0501149a561c`),
  `purust-node-buffer` (`ec5e285b798e`), `purust-node-process` (`166077b4d5d7`),
  `purust-numbers` (`5ba97b4263dd`), and `purust-prelude` (`793aabc89ae0`).

## [1.4.0] - 2026-12-27

### Added

- **Compact inline CoW prefix-keyed string B-tree (`StrBTree` for `Map String a`)**:
  - Added a persistent copy-on-write string B-tree representation (`Purust.MapIntrinsics.StrBTree`)
    with inline keys/values/children (zero per-node `Vec` heap allocations), 8-byte
    big-endian prefix scans, ordered `lookupGE`/`lookupGT`/`lookupLE`/`lookupLT`,
    `update`, `alter`, `filterWithKey`, `union`, `intersection`, and `difference`
    intrinsics preserving exact PureScript `Ord String` semantics across `Rc` and
    `--threaded` `Arc` modes.
- **Miri soundness, strict-provenance, and leak verification in CI (`npm run test:miri`)**:
  - Added `tests/miri.mjs` and wired the `miri` job into `.github/workflows/ci.yml`
    to run 12 Miri suites (`perceus_ptr` local/threaded, unmodified generated core
    runtime `Rc`/`Arc`, and real `purust-*` library FFI `Rc`/`Arc`) under both
    Stacked Borrows and Tree Borrows with `-Zmiri-strict-provenance`, leak, and
    data-race checks.
- **Cross-module acyclic typeclass monomorphization (`Purust.Opt.Monomorphization`, `Purust.Cache.Driver`)**:
  - Extended typeclass specialization across acyclic module boundaries with
    sound incremental cache invalidation in `Purust.Cache.Driver`, eliminating
    polymorphic dictionary dispatch on hot traversals and deferred combinators.

### Changed

- **Generalized `Map.alter`, `ST`/`STFnN` inference, staged closures, and typed record fields**:
  - Added inline overlapping trailing-`u64`/`u32`/`u16` big-endian comparisons in
    `cmp_str_fast` (`PursStringTraits`) for short SSO and shared strings.
  - Generalized `Map.alter` 1-argument lambda lowering (`EmitAlterOps`, `AvlAlter`
    generic `A` + `M: ?Sized` `#[inline]`) to pass `Option<Value>` directly without
    `Func1::Shared` or `&dyn Fn` overhead.
  - Added 2-argument `ST r t` unwrapping (`unwrapEffectResultTy`) and
    `STFnN`/`EffectFnN` return-type inference (`TypeInfer`), unlocking unboxed
    `i64` `STRef` scalarization inside `ST.while` / `ST.for` loops and deferred
    `ST` loop lowering (`AppSpecial`).
  - Added `EffectBind` associativity and pure-bind flattening (`Effects`) while
    preserving discarded scalar bindings and forwarded `UnboxedMaybe` locals.
  - Fixed `stageCoreFnFuncType` (`ModuleMetadata`) and `stageNeutralFuncType`
    (`ExprUtils`) so `ExprCase`/`Branch` expressions with non-trivial scrutinees
    or arm staging `Let` bindings preserve call-by-value staging instead of
    over-eta-expanding.
  - Added `FieldBoxedArray` typed record field layout specialization with full
    `--threaded` and `PurustFreeze` support, and extended flat-map `foldl` /
    `foldlWithIndex` lowering (`FlatMapAnalysis`, `EmitStreams`) to cover
    `FlatStr*` and `FlatTuple*` maps with both inline lambdas and pattern-matching
    or named callbacks.
  - Preserved `FromFoldableMapValuesArray` (`HashMap` build fusion) priority over
    generic `MapValuesToArray` for `Array.fromFoldable` on inline `Map` folds,
    while retaining zero-clone borrowed reads for non-fold maps.

### Fixed

- **Strict-provenance, Stacked Borrows, and concurrency soundness fixes**:
  - Fixed `FuncNRepr` (`CompactFuncN`) and `PursStringRepr` union provenance,
    `perceus_ptr` `Release`/`Acquire` slab drop ordering, and all 17 overlapping
    `std::ptr::copy` sites in `StrBTree`, `CowMaps`, and `LetOptBranch` to derive
    source and destination from a single `as_mut_ptr()`.
- **Codegen and workspace correctness fixes**:
  - Filtered synthetic `Record.Unsafe` class dependencies in `Workspace` to
    reachable modules so unreachable modules never emit dangling Cargo crate
    dependencies.
  - Hoisted `.borrow_class_shared::<T>().as_ref()` to the outermost expression in
    `AppBorrowArgs` (`emitChainRoot`) to eliminate `E0716` temporary-dropped errors
    on nested ADT constructor borrows.
  - Updated `scanPurustCoreUsageRaw` (`Threading.{js,rs,go}`) to mark
    `::try_unique_mut_in_value(` record updates (excluding read-only move-out
    accessors) as mutated so mutated closed records stay off the phase arena.
  - Fixed `DecoderSchemas` to construct `Value::Array` / `Value::IntArray` with
    `PerceusPtr::new`, and fixed `FnBody` (`tryPartialEta`, `emitGeneralEta`) to
    unbox returns when generating `__unboxed` companions.
  - Fixed `ShowRecord` type inference (`E0282`) on unboxed record fields and
    `AutoGpuZip` `IntItemsRef::Numbers` type matching (`E0308`).
  - Fixed `LetUnboxed` (`tryEmitBorrowedRefOrAdtLet`) to borrow `UnboxedMaybeRef`
    ADT payloads via `borrowedAdtVars` (`&InnerAdt` via `unwrap_class`) instead
    of misclassifying them as `&Value` in `borrowedRefValVars` (`E0599`), and
    guarded `EmitTailRecStep` `mbBorrowedRefJust` on `crate::UnknownType`.
  - Fixed `Purust.Cache.Driver`, `Purust.Cache.ModuleSummary`, and
    `Purust.Opt.Monomorphization` so incremental Release builds invalidate and
    re-emit cached defining modules whenever cross-module typeclass
    specializations are added, changed, or removed, while preserving cache hits
    and file mtimes on no-op rebuilds.
  - Fixed `perceus_ptr` `stack_tid_bits()` to Fibonacci-hash hardware thread
    pointers (`tpidrro_el0` on `darwin-arm64`, `tpidr_el0` on `linux-arm64`,
    `fs:[0]` on `linux-amd64`) so power-of-two thread stack strides never alias
    onto the same 5-bit owner tag.
- **`impl Drop for Value` compatibility and `Stream.pipe` slow-sender coverage (`purust-arrays`, `purust-node-fs`, `purust-node-http`)**:
  - Updated `purust-arrays` (`Data_Array_ST_unsafeFreeze_now`) and `purust-node-fs`
    (`wants_string`) to avoid `E0509` moves out of `Value` when `Value`
    implements `Drop`.
  - Added a 2 MiB rate-limited slow-sender `Stream.pipe` HTTP POST regression
    test in `purust-node-http`.

### Dependencies

- Pinned updated revisions in `bootstrap-sources.json`:
  `purust-arrays` (`d45489a4869e`), `purust-node-fs` (`965e53b19380`), and
  `purust-node-http` (`468df3a6d008`).

## [1.3.1] - 2026-12-27

### Fixed

- **Embedded `mu` scoped type-variable shadowing and partial constructor exports (`mu`)**:
  - Stopped inserting fresh skolems from implicit higher-rank expected `TForall`
    types (such as `ST.run`'s `forall r. ST r a` or higher-rank callback
    parameters) into lexical `scopedTyVars`, preventing false `TypesDoNotUnify`
    rejections when an outer `forall r.` shares a variable name with an inner
    higher-rank quantifier. Explicit `ExprTyped` annotations (`(e :: forall r. ...)`)
    still bind and shadow their own scoped type variables with full skolem-escape
    checks, matching `purs 0.15`.
  - Added `TransitiveDctorExportError` when a module exports a subset of a local
    data type's constructors (for example `module M (Shape(Circle))` without its
    sibling constructors), matching `purs 0.15`.
- **`Stream.pipe` duplicate prefix on large HTTP bodies and EOF ordering (`purust-node-streams`, `purust-node-http`)**:
  - Fixed `purust_stream_push` and `purust_stream_pipe` in `purust-node-streams`
    so chunks pushed onto an active flowing pipe emit directly without also
    buffering into `state.source`, while pre-pipe buffered chunks and post-pipe
    pushes drain in strict FIFO order without replaying a duplicated prefix.
    Guarded deferred `schedule_end` so `end` is never emitted ahead of pending
    buffered bytes or an active flowing drain.
  - Queued socket EOF (`purust_stream_end`) through the HTTP event queue in
    `purust-node-http` for both client responses and server requests so EOF
    never overtakes queued body chunks.

### Dependencies

- Pinned updated revisions in `bootstrap-sources.json` and `flake.nix`:
  `mu` (`144d274f9ca1`), `purust-node-streams` (`632a147bc60c`), and
  `purust-node-http` (`26ea908f3db2`).

## [1.3.0] - 2026-12-26

### Added

- **Embeddable Rust library output mode (`--lib`, `--lib-name`, `Purust.Workspace.Library`)**:
  - Added `--lib` and `--lib-name <name>` to emit a thread-safe, embeddable
    Rust library crate (`lib.rs` with typed re-exports, zero `main()`, and
    zero global `mimalloc` allocator override) consumable directly from
    external Rust applications and Cargo workspaces.
- **Scoped task-local phase arena (`perceus_ptr::PhaseArena::task_scope`)**:
  - Added lock-free `PhaseArena::task_scope()` with O(1) slab recycling across
    bounded task scopes, plus automatic `PauseArenaGuard` protection around
    `LazyCell`, `LazyThunk`, and `Effect.Unsafe.unsafePerformEffect`.
- **Dedicated `STCell<T>` and owned `PurustSTBuf` storage (`perceus_ptr`, `purust-arrays`, `purust-st`)**:
  - Added `STCell<T>` (zero-atomic `UnsafeCell` in local mode with debug
    re-entrancy checks; thread-safe `CellLock` in `--threaded` mode to preserve
    soundness for `Control.Monad.ST.Global.toEffect` across worker threads).
  - Updated `PurustSTBuf` to own its `Vec<T>` directly without
    `PerceusPtr::make_mut` overhead on every `push`/`poke`, and extended
    `STWorkerAnalysis` and `LocalSTArrayOpt` to unbox `&mut Vec<T>` across
    private helper functions and `ST.for`/`ST.while` loops.

### Changed

- **Lock-free 16-byte `struct FuncN` representation and non-escaping `&dyn Fn` companions (`Prelude`, `Companions`, `ClosureDefunc`)**:
  - Replaced `enum Func1..12` and the global 64-shard `RwLock<HashMap>`
    `__purust_func_adapters` registry with a compact 16-byte `#[repr(C)]`
    `FuncN` representation backed by lock-free `AdaptedNodeN` /
    `AdaptedVTableN` nodes (`ptr_eq`, `identity_addr`), eliminating adapter
    lock contention on large multi-threaded native binaries (1.6x to 2.1x less
    user CPU on large self-hosted/compiler workloads).
  - Added escape-analyzed `&dyn Fn` `__ho` companions with full TCO loop
    lowering for self-recursive higher-order combinators, non-tail
    `__purust_outline` guards, and `ClosureDefunc` support for `Record`/`Array`
    captures.
- **Native binary `__TEXT` compaction (-30% to -39%) with zero runtime regression**:
  - Added private companion dead-code pruning (`CompanionPruning`), eliminated
    exponential `2^k` duplication in `LetUnboxed`, introduced data-driven
    `RecordFieldDesc` record vtables (`RecordDescRuntime`) with fast
    `is_unique_raw_u32` CoW writes and direct closed-record `ShowRecord`
    access (`RecordPrimEmit`), unified boxed array fold/map helpers
    (`BoxedArrayOps`, `__purust_boxed_slice_cow`), and kept `Value::clone_heap`
    / `drop_heap` outlined while retaining inline scalar `is_copy_value` fast
    paths.
- **Parametric ADT monomorphization (`AdtMonomorph`)**:
  - Extended `AdtMonomorph` to propagate monomorphic private ADTs across
    standard polymorphic containers (`Either`, `Maybe`) while preserving
    conservative escape barriers (such as `unsafeCoerce`).

### Fixed

- **Parallel `Aff` runtime initialization (`purust-aff`)**:
  - Isolated `LazyAffInitScope` with a thread-local override (`LOCAL_LAZY_AFF_INIT`)
    and `Arc::ptr_eq`-guarded global cleanup so parallel `cargo test` threads
    no longer race on shared `Aff` runtime initialization.
- **Windows MSVC time FFI compatibility (`purust-js-date`, `purust-now`)**:
  - Pinned updated `purust-js-date` and `purust-now` revisions using MSVC
    `_localtime64_s` / `_mktime64` / `_mkgmtime64`.

### Dependencies

- Pinned updated revisions in `bootstrap-sources.json` and `flake.nix`:
  `purust-aff` (`0d7b098989af`), `purust-arrays` (`35b28e197a37`), `purust-st`
  (`6bc08f84b76c`), `purust-effect` (`b81bad29d4ed`),
  `purust-node-event-emitter` (`578e7c0d204f`), `purust-js-date`
  (`f35a873e43aa`), `purust-now` (`f70fbebf87e3`), and `polypurs`
  (`8427cba7464d`).

## [1.2.0] - 2026-12-26

### Added

- **Opt-in persistent build daemon (`Purust.Daemon`, `--daemon`, `purust daemon`)**:
  - Added an opt-in background build daemon over a private (`0600`) Unix socket
    that keeps Spago discovery, `mu` `WarmMuCache` interfaces, PBO metadata,
    and workspace file snapshots warm in RAM across incremental builds (with
    transparent local fallback, 30-minute idle shutdown, and daemon-safe
    `PhaseArena::enter_process()` / `exit_process()` slab lifecycle).
- **Reproducible Cargo lockfile enforcement (`--locked`)**:
  - Added the `--locked` CLI flag across all compiler hosts (JS, Rust, Go) to
    pass `--locked` directly to `cargo build`, and synchronized root
    `./Cargo.lock` into the generated workspace even for pure-PureScript or
    stdlib-only projects without a root `Cargo.toml`.
- **Native system and server library capabilities (`purust-node-*`)**:
  - Migrated `purust-node-http` and `purust-node-net` TLS support from
    `native-tls` (system OpenSSL) to pure-Rust `rustls` (`ring`,
    `rustls-pki-types`, `webpki-roots`), enabling fully static Linux musl
    builds without external OpenSSL libraries.
  - Added streaming HTTP/1.1 request/response framing to `purust-node-http`
    (`Content-Length` bodies of arbitrary size, `Transfer-Encoding: chunked`
    decoding and encoding, and multi-request HTTP/1.1 `keep-alive` connection
    reuse).
  - Implemented real Unix domain (IPC) sockets (`listenIpc`, `connectIpc`,
    `createConnectionIpc`, `addressIpc`, and socket file cleanup on close) in
    `purust-node-net`.
  - Implemented real POSIX signal interception (`libc::sigaction` with an
    async-signal-safe self-pipe dispatcher and automatic `SIG_DFL` restore) in
    `purust-node-process`.
- **Runtime, memory, and operational documentation**:
  - Documented non-collecting reference counting and cycle avoidance, default
    main/worker stack sizes (`PURUST_STACK_SIZE`, `PURUST_AFF_WORKERS`),
    `unsafe` runtime internals vs zero-`unsafe` FFI handle contracts,
    cross-compilation/static musl usage, third-party binary license notices,
    and `PURUST_NATIVE_OPT_LEVEL` / native compiler binary size breakdown
    across `README.md`, `docs/cli.md`, `docs/ffi.md`, `docs/ffi-ownership.md`,
    and `docs/limitations.md`.

### Fixed

- **Eliminated quadratic closure adapter chaining in recursive dictionary calls
  (`AbsEmit`, `TypeInfer`, `Prelude`, `Boxing`, `Threading`)**:
  - Fixed `FuncN` adapter wrapping when recursive polymorphic calls pass a
    function value through type-changing boundaries (such as `Data.List.Types.bindList`
    in list comprehensions), cutting 16k-element recursive chains from ~2.0 s
    to ~1-2 ms (>1000x faster, linear `O(n)`).
- **Eliminated quadratic `STArray.unsafeFreeze` / `freeze` array cloning
  (`LocalSTArrayOpt`, `Effects`, `PrimOp1`, `PrimOp2`, `PBO`)**:
  - Added read-only borrowed slice tracking for frozen local `STArray` values
    (eliminating `O(n^2)` copies inside loops such as `Data.Array.nubBy`,
    cutting 8k record deduplication from 161.9 ms to 0.49 ms / 330x faster),
    fixed `Array Number`/`Array Float32` slice unboxing in `viewSliceOf`, and
    unwrapped `SemTyped`/`SemTypeApp` in PBO `partial_unsafe_unsafePartial`.
- **Perceus in-place reuse through unboxed closed-record returns
  (`SimplifyBranches`, `LocalLitEmit`)**:
  - Extended Perceus dead-record disassembly (`deadRecPlan`) to
    `UnboxedRecord` and `UnboxedClosedRecord` return sites and preserved nested
    closed-record types across `stagedBound`, keeping returned collections
    uniquely owned (`Rc::strong_count == 1`) instead of triggering CoW clones
    (up to 2.1x faster on real DAG folds with compact `Ref` representations).
- **Embedded `mu` frontend typechecker parity (`mu`)**:
  - Added `EscapedSkolem` (matching `purs 0.15` including existential `mutate`
    and `MonoLocalBinds` rules) and `TransitiveExportError` checks to `mu`
    with 20 parity regression tests.
- **Maintainability module ceilings**:
  - Split `Purust.CodeGen.Array.EmitAnyAll` out of `EmitBasic.purs` and
    `Purust.CodeGen.Prelude.FastExn` out of `ValueImpl.purs`, bringing all 339
    compiler modules under the 800-line ceiling (`npm run check` green).

### Dependencies

- Pinned embedded `mu` (`93cebc1e6840`), `purescript-backend-optimizer`
  (`318e8044d773`), `purust-node-http` (`56250572dd37`), `purust-node-net`
  (`f090b25c358f`), and `purust-node-process` (`0e13b15d604a`) in
  `bootstrap-sources.json` and `flake.nix`.

## [1.1.0] - 2026-12-23

### Added

- **3-tier adaptive CPU/GPU auto-routing (`AutoPar`, `AutoGpu`, `Purwgsl.Kernel`)**:
  - Automatic cost-calibrated dispatch across single-core sequential loops,
    multi-core `purust_par` work-stealing CPU workers, and optional `purust_gpu`
    WGSL compute kernels (`map`/`mapWithIndex`, `filter`/`mapMaybe` stream
    compaction, `zipWith`, `scanl`, `foldl` over associative 32-bit `Int`
    monoids, flat closed `Int`-record kernels, 64x64 tiled MatMul, shared-memory
    histograms, `SHADER_F64` / explicit `Data.Float32` residency, and
    `--explain-routing` diagnostics).
  - Generic `Control.Parallel` pure fork-join lowering (`ParParallel`) and
    automatic divide-and-conquer fork-join recursion (`ForkJoinRec`,
    `ForkJoinRecGuard`, `PrivateArcAdts`) on the zero-dependency `purust_par`
    work-stealing runtime.
- **Flat unboxed `Array Record` (`FlatRecords`, `FlatRecFns`) and unified
  closed-record unboxing (`UnboxedClosedRecord`, `UnboxedRecRet`)**:
  - Contiguous `Vec<Record_R>` array storage with Perceus in-place reuse,
    nested `FieldRecord` embedding, closed-record function companions
    (`__flatrec`), and stack-eligible closed-record TCO/helper unboxing.
- **Autonomous Nix flake (`flake.nix`, `nix/purust.nix`, `docs/nix.md`,
  `.github/workflows/nix.yml`)**:
  - Reproducible offline Nix package, `checks`, and `default` / `application`
    devShells pinned directly to `bootstrap-sources.json` (`mu`,
    `purescript-backend-optimizer`, `purwgsl`, `purust-st`,
    `purust-unsafe-coerce`, `purust-assert`).
- **Additional codegen and runtime optimizations**:
  - Zero-cost labeled-block lowering for tail-only unit join-point thunks
    (`LetTailJoin`), scope-preserving `Let` transformations (`LetScope`),
    cross-module unboxed returns (`CrossUnboxedRet`), `Rc<T>`/`&Value` borrow
    specializations (`RcPborrow`, `ValBorrowFns`), write-only batch `Map.insert`
    accumulation (`BatchStrInsert`), static-slice constant CAF arrays
    (`ConstSliceOpt`), `Value::EmptyArray` / `Value::FastClass`, and dedicated
    UTF-16 string search runtime helpers (`StringSearch`).
- **Sanitized release qualification gate (`tools/ci/private-corpus-gate.mjs`)**:
  - Optional external qualification dispatch/verify gate integrated into
    `.github/workflows/ci.yml` and `.github/workflows/publish.yml`.

### Fixed

- **Unboxed constructor string borrows (`StringAppendEmit`, `FusedOptEmit`,
  `PrimOp2`)**:
  - Emit native Rust `Option::Some` / `Result::Ok` / `Result::Err` / tuple /
    unboxed-ADT borrows when projecting string fields of `unboxedVars` locals
    inside `OpStringAppend` (`showStringImpl` chains), `OpStringOrd`, and
    `Data.Ord.ordStringImpl`, preventing type mismatches against boxed `Rc`
    enum patterns in both `Rc` and `Arc` (`--threaded`) modes.
- **Documentation & module inventory**:
  - Synchronized `docs/internals/module-map.md` across all 336 `src/` modules.

### Dependencies

- Pinned embedded `mu` (`478463ad9b3d`), `purescript-backend-optimizer`
  (`a9956e7987bd`), `purwgsl` (`89e6444d3868`), and all 57 `purust-*` FFI
  library ports in `bootstrap-sources.json` (including updated `EmptyArray` /
  `FastClass` / `Data.Int.Bits` / `SyncParBatch` / `String` / `Set` support).

## [1.0.0] - 2026-12-17

First official stable release of `purust`, the self-hosted autonomous PureScript-to-Rust AOT compiler.

### Added

- **Full 151/151 Stable `polypurs` benchmark suite (0 WIP)**:
  all 151 benchmarks (core, library, algorithmic, optics, MTL, RowToList,
  Variant, existential fold, and diagnostics) run with exact oracle validation:
  **`15.35 ms`** total (**`0.61x` vs C `-O3`**, **`0.045x` vs `purs` JS** /
  **22.2x faster**, `G/C = 0.91x`, `μ/C = 1.19x`, `Q₂/C = 1.08x`,
  `Q₄/C = 3.62x`, `G/JS = 0.013x`, `Q₂/JS = 0.019x`), #1 overall ahead of
  `gopurs` (`23.24 ms`) and `C -O3` (`25.03 ms`).
- **Self-hosted Rust native compiler (`tools/build-native.sh --self-host`)**:
  `purust` compiles itself (`mu` + `purescript-backend-optimizer` + `purust`)
  natively to Rust (`bin/purust-native`) with Stage 1 / Stage 2 byte-identical
  fixed-point verification, requiring zero Node.js, zero `purs`, and zero Go.
- **Zero-config root `Cargo.toml` crate integration & grouped Cargo workspaces
  (`Purust.Workspace.Grouping`)**: pure PureScript apps and all 57 official
  `purust-*` libraries need zero `Cargo.toml`; third-party crates live in a
  single standard root `Cargo.toml` (with optional `Cargo.lock` and
  `--cargo-toml <path>`). Modules are grouped into balanced Cargo workspace
  crates for fast cold and incremental compilation (`b8x` 2,711 modules:
  `27.11 s` total in `--dev`, `0.56x /JS`, with `5.98 s` across 3 incremental
  edits).
- **Idiomatic `&mut H`, consuming `H`, and ergonomic `String` / `Array` Rust FFI
  (`Purust.Ffi.Handles`, `Purust.Ffi.AdaptReturn`)**:
  - Automatic zero-`unsafe` handle wrappers based on per-module usage: read-only
    `&H` handles remain raw `Rc<H>` / `Arc<H>` (zero overhead); `&mut H` in
    `Effect` / `EffectFnN` / `EffectFnAff` wraps automatically in `RefCell`
    (sync `Rc`), `std::sync::Mutex` (threaded `Arc` without async borrows), or
    `tokio::sync::Mutex` (when an `async fn` borrows `&H` / `&mut H`);
    non-`Clone` handles with both `&mut H` and by-value consumption (or explicit
    `// purust:consume`) wrap automatically in `Option<H>` with catchable
    `"already consumed"` errors and pre-`.await` lock release.
  - Non-poisoning sync error guards, deadlock-free same-call `Rc::ptr_eq` /
    `Arc::ptr_eq` aliasing detection and callback reentrancy handling,
    `Option<&mut H>` support, 0-arg `Effect Unit` -> `impl Fn()` callbacks, and
    borrowed `&str` / `&[T]` return adaptation before lock guards drop.
  - Zero-copy `&[i64]` / `&[i32]` / `&[f64]` / `&[Value]` / `Cow<'_, [T]>`
    slice borrowing, multi-form Rust `String` (`Cow<'_, str>`, `Box<str>`,
    `Rc<str>`, `Arc<str>`, `impl AsRef<str>`, `impl Into<String>`) and `Array`
    (`Box<[T]>`, `Rc<[T]>`, `Arc<[T]>`, `impl AsRef<[T]>`,
    `impl IntoIterator<Item = T>`) signatures, and explicit `compile_error!`
    diagnostics rejecting `&mut` in pure functions and `&mut [T]` / `&mut Vec<T>`
    on immutable PureScript `Array` values.
- **3-platform CI qualification and reviewed release pipeline
  (`.github/workflows/ci.yml`, `.github/workflows/publish.yml`)**:
  - Smart scope planner (`tools/ci/policy.mjs`), quick `linux-amd64` +
    `arch-linux-arm64` checks on PRs/branches, and full 3-platform
    (`linux-amd64`, `linux-arm64`, `darwin-arm64`) qualification on `v*` tags
    and `workflow_dispatch` (`full=true`).
  - Sharded upstream PureScript passing fixture runner (`tools/test-passing.mjs`,
    309 active fixtures via embedded `mu` in both `--dev` and Release) and
    sharded 57-library runner (`tools/test-libraries.mjs`, with git pin
    verification).
  - Deterministic npm packaging (`purust-1.0.0.tgz`, 0 runtime dependencies,
    verified byte-identical across all 3 platforms), ELF/Mach-O native binary
    verification, CycloneDX 1.6 SBOM, `actions/attest@v4` GitHub OIDC build
    provenance and SBOM signing, offline packaged JS + native smoke suite
    (`tools/release/release-smoke.mjs`), idempotent draft GitHub releases
    (`tools/ci/release-draft.mjs`), and separate reviewed publication workflow
    with post-publish registry verification.
- **3-layer CI `polypurs` compile-time & runtime guardrail with same-runner
  A/B comparison** (`tools/ci-benchmark-guard.mjs`, `tools/ci-benchmark-baseline.json`,
  `--profile-build`, `--base-compiler`): blocks regressions on module
  completeness, rewrite-limit warnings, incremental mtime preservation, emitted
  Rust code size, structural codegen sentinels, exact oracle validation, compile
  time ceilings, same-runner C11 `-O3` macro-40 ratio, calibrated total runtime,
  and same-runner interleaved PR A/B execution.
- **Idiomatic Rust FFI & `purust_core` FFI primitives**
  ([`docs/ffi-idiomatic.md`](docs/ffi-idiomatic.md)): write plain `pub fn`,
  `pub async fn`, `pub const`, polymorphic generics (`<T: Clone>`, `<A, B>`),
  `Tuple` (`(A, B)` ↔ `Data.Tuple.Tuple`), `Result<T, E>`, `Option<T>` (`Maybe` /
  `Nullable`), `Vec<T>` / `&[T]`, UTF-8 `&str` / `String` (with `RawString`
  lossless UTF-16 opt-out), local structs for closed records, opaque handles,
  `impl Fn` callbacks, `r#<kw>` / `// purust:export` / `#[purust(name = "...")]`
  keyword exports, and compile-time `compile_error!` arity diagnostics, with
  zero module prefixes or manual `Effect`/`EffectFnAff` boilerplate, while
  remaining 100% backwards-compatible with legacy prefixed `.rs` files.
- **Maintainable modular compiler architecture & convention checker**
  (`tools/check-conventions.mjs`, `docs/conventions.md`): decomposed
  `CodeGen.purs` (`39,137 -> 666` lines across acyclic `Purust.CodeGen.*` and
  `Purust.CodeGen.Expr.*` layers), `MapIntrinsics.purs` (`4,006 -> 348` lines
  + `Purust.MapIntrinsics.*`), `IdiomaticFfi.purs` (`Purust.Ffi.*`), and
  `Main.purs` (`Main.Init`) with verified byte-for-byte parity and zero
  performance loss.
- **Automatic concurrency selection (`Purust.Threading.detectThreadedReason`)**:
  automatically switches from zero-atomic single-threaded `Rc` to multi-threaded
  `Arc` + Tokio whenever `Effect.Aff`, `Effect.AVar`, async Node I/O, or
  async/threaded Rust FFI (`pub async fn`, `tokio::`, `thread::spawn`, `rayon::`)
  is reachable from `--main`, removing the need for manual concurrency flags in
  everyday usage (`--threaded` / `--single-threaded` remain accepted as internal
  overrides).
- **Project scaffolding (`purust init [dir] [--force]`)**: generates a runnable
  zero-dependency PureScript + idiomatic Rust starter project (`spago.yaml`,
  `src/Main.purs`, `src/Main.rs`, `.gitignore`).
- **One-command Cargo builds**: `-o <path>` / `--bin <path>` compiles the
  emitted Rust workspace with Cargo and atomically installs the executable;
  `--build` compiles to `<output>/app`.
- **Build profiles**: `--dev` (fast unoptimized Cargo dev profile) and
  `--release` (default, `opt-level = 3`, `lto = "thin"`, `debug = false`).
- **Foreground watch mode (`--watch`)**: watches `.purs`, `.rs`, `Cargo.toml`,
  `spago.yaml`, and `spago.lock` and triggers incremental rebuilds on change.
- **Verbosity & CLI ergonomics**: `-v` / `-V` / `--version`, `-q` / `--quiet`,
  `--verbose`, `--profile-build`, `--rewrite-limit <n>`, `--ffi` alias,
  auto-enabling test sources when `--main Test` / `--main Test.*` is passed,
  and automatic launcher fallback (`bin/purust` -> `bin/purust.js`) when
  `bin/purust-native` is absent.
- **Reachable `--main` module pruning** and **incremental Cargo mtime
  preservation**: skips emitting unreachable modules and avoids rewriting
  unchanged `.rs` / `Cargo.toml` files so `cargo build` skips untouched crates.
- **Installer, pinned manifest, docs, and examples**: `install.sh`,
  `bootstrap-sources.json`, `tools/bootstrap-checksums.mjs`, full user &
  internals docs under `docs/`, runnable `examples/{hello-world,hello-ffi,ffi-session,linearity-lab}`.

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
