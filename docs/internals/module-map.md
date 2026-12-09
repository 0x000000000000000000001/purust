# Module map

Every `.purs` module under `src/` has exactly one row in this table. Verified
automatically by `npm run check:docs` (`tools/check-docs.mjs`).

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Main`<br>`src/Main.purs` | Driver | CLI entry point, `init` scaffolding, pipeline orchestration, Cargo build, and `--watch` integration. |
| `Purust.ASTCollector`<br>`src/Purust/ASTCollector.purs` | Prepare | Collects record shapes and structural AST metadata from optimized modules. |
| `Purust.BalancedLoop`<br>`src/Purust/BalancedLoop.purs` | Rewrite | Detects balanced 2-child tree builders paired with closed read-only consumers and emits iterative slab-backed workers. |
| `Purust.Build`<br>`src/Purust/Build.purs` | Optimize | Parallel module optimization and dependency-ordered build scheduling. |
| `Purust.CLI`<br>`src/Purust/CLI.purs` | Driver | Command-line flag parsing helpers and formatted usage text. |
| `Purust.ChildBranchPrinter`<br>`src/Purust/ChildBranchPrinter.purs` | Emit | Emits Rust predicate helpers for post-call child-slot reuse guards. |
| `Purust.ChildBranches`<br>`src/Purust/ChildBranches.purs` | Rewrite | Analyzes branch guard paths to detect safe child-slot ADT reuse. |
| `Purust.ChildCalls`<br>`src/Purust/ChildCalls.purs` | Rewrite | Identifies closed constructor-returning recursive calls eligible for child-slot reuse. |
| `Purust.ChildUpdates`<br>`src/Purust/ChildUpdates.purs` | Rewrite | Plans in-place child-slot field updates on uniquely owned ADT nodes. |
| `Purust.ClassFields`<br>`src/Purust/ClassFields.purs` | Prepare | Resolves superclass dictionary field layouts from TAST `classDecls`. |
| `Purust.CodeGen`<br>`src/Purust/CodeGen.purs` | Emit | Core PureScript-to-Rust expression, declaration, and module code generator. |
| `Purust.CodeGen.FfiRuntime`<br>`src/Purust/CodeGen/FfiRuntime.purs` | Runtime | Generates Level-B idiomatic FFI primitives in `purust_core` (`PurustExceptionError`, `Value` helpers, `CancelToken`, `purust_core::aff`). |
| `Purust.CodeGen.Prelude`<br>`src/Purust/CodeGen/Prelude.purs` | Runtime | Generates the `purust_core` crate (`Value`, `Func1`..`Func10`, `int_mul`, `Record_*` structs). |
| `Purust.CodeGen.Traversals`<br>`src/Purust/CodeGen/Traversals.purs` | Runtime | Generates monomorphic typed array/range traversal kernels in `purust_core::typed`. |
| `Purust.DataLayout`<br>`src/Purust/DataLayout.purs` | Prepare | Classifies nullary value enums, boxed ADTs, and opaque foreign handle types. |
| `Purust.DecoderSchemas`<br>`src/Purust/DecoderSchemas.purs` | Rewrite | Specializes typed JSON decoder schemas for fast object decoding. |
| `Purust.Dependencies`<br>`src/Purust/Dependencies.purs` | Prepare | Computes transitive module import graphs for crates and pruning. |
| `Purust.Emission`<br>`src/Purust/Emission.purs` | Emit | Parallel per-module Rust emission harness across compiler hosts. |
| `Purust.EndoWorkers`<br>`src/Purust/EndoWorkers.purs` | Rewrite | Detects strict endomorphism/closure-chain producers and emits defunctionalized flat loop workers. |
| `Purust.FfiCargo`<br>`src/Purust/FfiCargo.purs` | Host | Parses and validates pinned Cargo dependencies from `.rs.cargo.json` sidecars. |
| `Purust.FieldPermutationPrinter`<br>`src/Purust/FieldPermutationPrinter.purs` | Emit | Emits Rust in-place ADT field permutation helpers (e.g. RBTree rotations). |
| `Purust.FieldPermutations`<br>`src/Purust/FieldPermutations.purs` | Rewrite | Detects exclusive multi-node ADT rotations that can permute fields in place. |
| `Purust.ForeignTypes`<br>`src/Purust/ForeignTypes.purs` | Host | Scans Rust FFI files for forwarded and unbound foreign type declarations. |
| `Purust.Frontend.Compile`<br>`src/Purust/Frontend/Compile.purs` | Frontend | Runs embedded `mu`, manages `.mu-cache`, filters library warnings, and prunes unreachable modules. |
| `Purust.Frontend.MuBridge`<br>`src/Purust/Frontend/MuBridge.purs` | Frontend | Converts in-memory `mu` TAST modules directly into PBO `CoreFn` representations. |
| `Purust.Frontend.MuHost`<br>`src/Purust/Frontend/MuHost.purs` | Host | Host filesystem, glob, cache, and performance primitives for the embedded `mu` frontend. |
| `Purust.Frontend.SpagoSources`<br>`src/Purust/Frontend/SpagoSources.purs` | Frontend | Discovers `.purs` sources and FFI roots from `spago.yaml` and `spago.lock`. |
| `Purust.Frontend.Watch`<br>`src/Purust/Frontend/Watch.purs` | Frontend | Foreground `--watch` rebuild loop coordinating change detection and incremental compilation. |
| `Purust.FunctionFusion`<br>`src/Purust/FunctionFusion.purs` | Rewrite | Fuses counted function producers (`Data.Function.applyN` / repeated composition). |
| `Purust.GenericFusion`<br>`src/Purust/GenericFusion.purs` | Rewrite | Deforests `genericEq`, `genericCompare`, and `genericShow` directly into native ADT switches and module workers. |
| `Purust.Host.Cargo`<br>`src/Purust/Host/Cargo.purs` | Host | Invokes `cargo build` and atomically installs compiled executables for `-o` / `--build`. |
| `Purust.Host.Watch`<br>`src/Purust/Host/Watch.purs` | Host | Host file-watching primitive polling source directories for `.purs`/`.rs`/Spago changes. |
| `Purust.IdiomaticFfi`<br>`src/Purust/IdiomaticFfi.purs` | Emit | Parses idiomatic `.rs` FFI modules and generates typed crate-root bridges (`Effect`, `EffectFnAff`, records, handles, callbacks) while keeping legacy `.rs` files verbatim. |
| `Purust.ListFusion`<br>`src/Purust/ListFusion.purs` | Rewrite | Fuses intermediate `Data.List` pipelines into direct loops. |
| `Purust.ListIntrinsics`<br>`src/Purust/ListIntrinsics.purs` | Emit | Emits ABI-compatible native `Data.List` runtime helpers and fused call-site loops (`length`, `reverse`, `map`, `filter`, `sortBy`, `groupBy`, `zipWith`). |
| `Purust.LocalNames`<br>`src/Purust/LocalNames.purs` | Prepare | Assigns deterministic collision-free local Rust variable names across nested scopes. |
| `Purust.MapIntrinsics`<br>`src/Purust/MapIntrinsics.purs` | Emit | Emits ABI-compatible native AVL `Data.Map`/`Data.Set` runtime helpers with Perceus reuse and borrowed-key call-site dispatch. |
| `Purust.Metrics`<br>`src/Purust/Metrics.purs` | Host | Phase timing, quiet/verbose output gating, and formatted summary logging. |
| `Purust.ModuleMetadata`<br>`src/Purust/ModuleMetadata.purs` | Prepare | Builds global arities, class field tables, and record shape inventories across modules. |
| `Purust.ModuleValues`<br>`src/Purust/ModuleValues.purs` | Runtime | Identifies eligible zero-arity module values and emits thread-local memoization cells. |
| `Purust.Monomorphization`<br>`src/Purust/Monomorphization.purs` | Rewrite | Global polymorphic specialization pass for `--monomorphize`. |
| `Purust.NativeArrays`<br>`src/Purust/NativeArrays.purs` | Runtime | Embedded Rust runtime helpers for native `Array` operations. |
| `Purust.OwnedFields`<br>`src/Purust/OwnedFields.purs` | Rewrite | Detects uniquely owned ADT field transfers to avoid redundant `Rc::clone`. |
| `Purust.RecordBorrows`<br>`src/Purust/RecordBorrows.purs` | Rewrite | Identifies read-only scalar record projections that can borrow without cloning. |
| `Purust.RecordFields`<br>`src/Purust/RecordFields.purs` | Runtime | Embedded `RecordFields` and `SharedRecord` runtime backing dynamic records and `Foreign.Object`. |
| `Purust.RecordScalarCalls`<br>`src/Purust/RecordScalarCalls.purs` | Rewrite | Summarizes scalar field dependencies for record-worker specialization. |
| `Purust.RecordScalarization`<br>`src/Purust/RecordScalarization.purs` | Rewrite | Scalarizes hot record-passing loops into flat scalar parameters. |
| `Purust.RecordUpdates`<br>`src/Purust/RecordUpdates.purs` | Rewrite | Plans in-place nested record updates when the base record is uniquely owned. |
| `Purust.ReturnCells`<br>`src/Purust/ReturnCells.purs` | Rewrite | Rewrites constructor returns to reuse a consumed caller cell (`__purust_cell`). |
| `Purust.ReuseFields`<br>`src/Purust/ReuseFields.purs` | Rewrite | Detects in-place scalar field updates on reused ADT cells. |
| `Purust.Runtime`<br>`src/Purust/Runtime.purs` | Runtime | Writes embedded `perceus_ptr` runtime crates, microtask runner, and mtime-preserving files. |
| `Purust.ShareNullaries`<br>`src/Purust/ShareNullaries.purs` | Rewrite | Shares and reuses nullary ADT constructor allocations within a binding. |
| `Purust.StateIdentityOps`<br>`src/Purust/StateIdentityOps.purs` | Emit | Specializes `Control.Monad.State.Trans` dictionaries instantiated on `Data.Identity` to avoid nested `Identity`/`ap` closures. |
| `Purust.Threading`<br>`src/Purust/Threading.purs` | Emit | Rewrites emitted Rust and prelude sources between `Rc` and `--threaded` `Arc` / Tokio. |
| `Purust.ThunkFusion`<br>`src/Purust/ThunkFusion.purs` | Rewrite | Eliminates redundant intermediate thunk allocations in producer pipelines. |
| `Purust.Utf16`<br>`src/Purust/Utf16.purs` | Runtime | UTF-16 code-unit literal encoding and `purust_core` string/char boundary helpers. |
| `Purust.Version`<br>`src/Purust/Version.purs` | Driver | Generated module exposing the `package.json` compiler version string. |
| `Purust.Workspace`<br>`src/Purust/Workspace.purs` | Emit | Emits the standalone Cargo workspace manifest, crate files, FFI wiring, and `main.rs`. |
