# Module map

Every `.purs` module under `src/` has exactly one row below. Verified
automatically by `npm run check:docs` (`tools/check-docs.mjs`).

## Driver and CLI

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Main`<br>`src/Main.purs` | Driver | CLI entry point, pipeline orchestration, Cargo build invocation, and `--watch` dispatch. |
| `Main.Init`<br>`src/Main/Init.purs` | Driver | `purust init` starter project scaffolding (Spago manifest, PureScript entrypoint, and idiomatic Rust FFI starter). |
| `Purust.CLI`<br>`src/Purust/CLI.purs` | Driver | Command-line flag parsing helpers and formatted usage text. |
| `Purust.Metrics`<br>`src/Purust/Metrics.purs` | Host | Phase timing, quiet/verbose output gating, `--profile-build` reporting, and formatted summary logging. |
| `Purust.Version`<br>`src/Purust/Version.purs` | Driver | Generated module exposing the `package.json` compiler version string. |

## Frontend and Host Integration

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.Frontend.Compile`<br>`src/Purust/Frontend/Compile.purs` | Frontend | Runs embedded `mu`, manages `.mu-cache`, filters library warnings, and prunes unreachable modules. |
| `Purust.Frontend.MuBridge`<br>`src/Purust/Frontend/MuBridge.purs` | Frontend | Converts in-memory `mu` TAST modules directly into PBO `CoreFn` representations. |
| `Purust.Frontend.MuHost`<br>`src/Purust/Frontend/MuHost.purs` | Host | Host filesystem, glob, cache, and performance primitives for the embedded `mu` frontend. |
| `Purust.Frontend.SpagoSources`<br>`src/Purust/Frontend/SpagoSources.purs` | Frontend | Discovers `.purs` sources and FFI roots from `spago.yaml` and `spago.lock`. |
| `Purust.Frontend.Watch`<br>`src/Purust/Frontend/Watch.purs` | Frontend | Foreground `--watch` rebuild loop coordinating change detection and incremental compilation. |
| `Purust.Host.Cargo`<br>`src/Purust/Host/Cargo.purs` | Host | Invokes `cargo build` and atomically installs compiled executables for `-o` / `--build`. |
| `Purust.Host.Watch`<br>`src/Purust/Host/Watch.purs` | Host | Host file-watching primitive polling source directories for `.purs`/`.rs`/Spago changes. |
| `Purust.FfiCargo`<br>`src/Purust/FfiCargo.purs` | Host | Parses and validates pinned Cargo dependencies from `.rs.cargo.json` sidecars. |
| `Purust.ForeignTypes`<br>`src/Purust/ForeignTypes.purs` | Host | Scans Rust FFI files for forwarded and unbound foreign type declarations. |

## Idiomatic Rust FFI

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.IdiomaticFfi`<br>`src/Purust/IdiomaticFfi.purs` | Emit | Public facade delegating idiomatic Rust FFI parsing and bridge synthesis to `Purust.Ffi.*`. |
| `Purust.Ffi.Lexer`<br>`src/Purust/Ffi/Lexer.purs` | Emit | Lightweight Rust token scanner for idiomatic `.rs` FFI files (attributes, comments, raw strings, literals). |
| `Purust.Ffi.Parser`<br>`src/Purust/Ffi/Parser.purs` | Emit | Parses `pub fn`, `pub async fn`, `pub const`, `pub struct`, generics, tuples, and export attributes from `.rs` FFI modules. |
| `Purust.Ffi.Types`<br>`src/Purust/Ffi/Types.purs` | Emit | PureScript type classifiers, record-struct field matching, and Rust type-alias/generic parameter resolution. |
| `Purust.Ffi.Adapt`<br>`src/Purust/Ffi/Adapt.purs` | Emit | Parameter, return value, callback, struct, tuple, and handle adaptation between PureScript ABI and Rust. |
| `Purust.Ffi.Bridge`<br>`src/Purust/Ffi/Bridge.purs` | Emit | Generates typed crate-root bridges (`Effect`, `EffectFnAff`, uncurried `FnN`, pure values) and arity diagnostics while keeping legacy `.rs` files verbatim. |

## Preparation and Whole-Program Analysis

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.ASTCollector`<br>`src/Purust/ASTCollector.purs` | Prepare | Collects record shapes and structural AST metadata from optimized modules. |
| `Purust.Build`<br>`src/Purust/Build.purs` | Optimize | Parallel module optimization and dependency-ordered build scheduling. |
| `Purust.ClassFields`<br>`src/Purust/ClassFields.purs` | Prepare | Resolves superclass dictionary field layouts from TAST `classDecls`. |
| `Purust.DataLayout`<br>`src/Purust/DataLayout.purs` | Prepare | Classifies nullary value enums, boxed ADTs, and opaque foreign handle types. |
| `Purust.Dependencies`<br>`src/Purust/Dependencies.purs` | Prepare | Computes transitive module import graphs for crates and pruning. |
| `Purust.LocalNames`<br>`src/Purust/LocalNames.purs` | Prepare | Assigns deterministic collision-free local Rust variable names across nested scopes. |
| `Purust.ModuleMetadata`<br>`src/Purust/ModuleMetadata.purs` | Prepare | Builds global arities, class field tables, and record shape inventories across modules. |
| `Purust.RecordLayouts`<br>`src/Purust/RecordLayouts.purs` | Prepare | Whole-program uniform-scalar layout analysis for closed PureScript records with `DynamicRecord` widening fallback. |

## Optimization and Specialization Rewrites

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.AdtMonomorph`<br>`src/Purust/AdtMonomorph.purs` | Rewrite | Whole-program polymorphic ADT monomorphization specializing closed data types at concrete ground type instantiations. |
| `Purust.BalancedLoop`<br>`src/Purust/BalancedLoop.purs` | Rewrite | Detects balanced 2-child tree builders paired with closed read-only consumers and emits iterative slab-backed workers. |
| `Purust.ChildBranchPrinter`<br>`src/Purust/ChildBranchPrinter.purs` | Emit | Emits Rust predicate helpers for post-call child-slot reuse guards. |
| `Purust.ChildBranches`<br>`src/Purust/ChildBranches.purs` | Rewrite | Analyzes branch guard paths to detect safe child-slot ADT reuse. |
| `Purust.ChildCalls`<br>`src/Purust/ChildCalls.purs` | Rewrite | Identifies closed constructor-returning recursive calls eligible for child-slot reuse. |
| `Purust.ChildUpdates`<br>`src/Purust/ChildUpdates.purs` | Rewrite | Plans in-place child-slot field updates on uniquely owned ADT nodes. |
| `Purust.DecoderSchemas`<br>`src/Purust/DecoderSchemas.purs` | Rewrite | Specializes typed JSON decoder schemas for fast object decoding. |
| `Purust.EndoWorkers`<br>`src/Purust/EndoWorkers.purs` | Rewrite | Detects strict endomorphism/closure-chain producers and emits defunctionalized flat loop workers. |
| `Purust.FieldPermutationPrinter`<br>`src/Purust/FieldPermutationPrinter.purs` | Emit | Emits Rust in-place ADT field permutation helpers (e.g. RBTree rotations). |
| `Purust.FieldPermutations`<br>`src/Purust/FieldPermutations.purs` | Rewrite | Detects exclusive multi-node ADT rotations that can permute fields in place. |
| `Purust.FunctionFusion`<br>`src/Purust/FunctionFusion.purs` | Rewrite | Fuses counted function producers (`Data.Function.applyN` / repeated composition). |
| `Purust.GenericFusion`<br>`src/Purust/GenericFusion.purs` | Rewrite | Deforests `genericEq`, `genericCompare`, and `genericShow` directly into native ADT switches and module workers. |
| `Purust.ListFusion`<br>`src/Purust/ListFusion.purs` | Rewrite | Fuses intermediate `Data.List` pipelines into direct loops. |
| `Purust.Monomorphization`<br>`src/Purust/Monomorphization.purs` | Rewrite | Global polymorphic specialization pass for `--monomorphize`. |
| `Purust.OwnedFields`<br>`src/Purust/OwnedFields.purs` | Rewrite | Detects uniquely owned ADT field transfers to avoid redundant `Rc::clone`. |
| `Purust.RecordBorrows`<br>`src/Purust/RecordBorrows.purs` | Rewrite | Identifies read-only scalar record projections that can borrow without cloning. |
| `Purust.RecordScalarCalls`<br>`src/Purust/RecordScalarCalls.purs` | Rewrite | Summarizes scalar field dependencies for record-worker specialization. |
| `Purust.RecordScalarization`<br>`src/Purust/RecordScalarization.purs` | Rewrite | Scalarizes hot record-passing loops into flat scalar parameters. |
| `Purust.RecordUpdates`<br>`src/Purust/RecordUpdates.purs` | Rewrite | Plans in-place nested record updates when the base record is uniquely owned. |
| `Purust.ReturnCells`<br>`src/Purust/ReturnCells.purs` | Rewrite | Rewrites constructor returns to reuse a consumed caller cell (`__purust_cell`). |
| `Purust.ReuseFields`<br>`src/Purust/ReuseFields.purs` | Rewrite | Detects in-place scalar field updates on reused ADT cells. |
| `Purust.ShareNullaries`<br>`src/Purust/ShareNullaries.purs` | Rewrite | Shares and reuses nullary ADT constructor allocations within a binding. |
| `Purust.StateIdentityOps`<br>`src/Purust/StateIdentityOps.purs` | Emit | Specializes `Control.Monad.State.Trans` dictionaries instantiated on `Data.Identity` to avoid nested `Identity`/`ap` closures. |
| `Purust.ThunkFusion`<br>`src/Purust/ThunkFusion.purs` | Rewrite | Eliminates redundant intermediate thunk allocations in producer pipelines. |

## Code Generation (`Purust.CodeGen.*`)

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.CodeGen`<br>`src/Purust/CodeGen.purs` | Emit | Thin top-level orchestrator emitting module headers, ADT/class definitions, bindings, and worker exports. |
| `Purust.CodeGen.Types`<br>`src/Purust/CodeGen/Types.purs` | Emit | Shared codegen options, module/expression contexts (`ExprCtx`), and the `EmitExprFn` callback type. |
| `Purust.CodeGen.TypeRepr`<br>`src/Purust/CodeGen/TypeRepr.purs` | Emit | Rust type rendering, identifier sanitization, boxing/unboxing conversions, and host-accelerated naming FFI. |
| `Purust.CodeGen.IrCore`<br>`src/Purust/CodeGen/IrCore.purs` | Emit | Neutral-IR predicates, free-variable checks, substitution, and expression shape helpers. |
| `Purust.CodeGen.IrAnalysis`<br>`src/Purust/CodeGen/IrAnalysis.purs` | Emit | Local escape, borrow, string-borrow, and reuse analyses on neutral IR expressions. |
| `Purust.CodeGen.IrSimplify`<br>`src/Purust/CodeGen/IrSimplify.purs` | Emit | Local IR normalization, beta-reduction, branch simplification, and scalar narrowing rewrites. |
| `Purust.CodeGen.ArrayAnalysis`<br>`src/Purust/CodeGen/ArrayAnalysis.purs` | Emit | Recognizes fusible array pipelines, typed array folds, and `STArray` worker patterns. |
| `Purust.CodeGen.ListAnalysis`<br>`src/Purust/CodeGen/ListAnalysis.purs` | Emit | Recognizes fusible `Data.List` folds, scans, builders, and monomorphic list loops. |
| `Purust.CodeGen.MapAnalysis`<br>`src/Purust/CodeGen/MapAnalysis.purs` | Emit | Recognizes read-only/linear `Data.Map`/`Data.Set` patterns, flat hash maps, and unboxed tuple keys. |
| `Purust.CodeGen.LoopAnalysis`<br>`src/Purust/CodeGen/LoopAnalysis.purs` | Emit | Tail-call, mutual-recursion, cyclic-view, and scalar-accumulator loop classification. |
| `Purust.CodeGen.AbsEmit`<br>`src/Purust/CodeGen/AbsEmit.purs` | Emit | Emits Rust closures (`Func1`..`Func10`), capture lists, and curried function wrappers. |
| `Purust.CodeGen.AppEmit`<br>`src/Purust/CodeGen/AppEmit.purs` | Emit | Emits saturated/curried function calls, uncurried calls, and specialized dictionary dispatches. |
| `Purust.CodeGen.ArrayEmit`<br>`src/Purust/CodeGen/ArrayEmit.purs` | Emit | Emits fused array pipelines, typed `Int32Array`/`NumberArray` loops, and `STArray` mutating workers. |
| `Purust.CodeGen.EffectEmit`<br>`src/Purust/CodeGen/EffectEmit.purs` | Emit | Emits `Effect` binds, pure/defer blocks, `ST` regions, and discarded-unit fast paths. |
| `Purust.CodeGen.ListEmit`<br>`src/Purust/CodeGen/ListEmit.purs` | Emit | Emits fused `Data.List` loops, monomorphic list builders, and tail-recursive list consumers. |
| `Purust.CodeGen.MapEmit`<br>`src/Purust/CodeGen/MapEmit.purs` | Emit | Emits specialized `Data.Map`/`Data.Set` lookups, updates, `StackStr` probes, and flat hash map loops. |
| `Purust.CodeGen.PrimEmit`<br>`src/Purust/CodeGen/PrimEmit.purs` | Emit | Emits primitive arithmetic, comparisons, exhaustive `Ord` branch collapse, and string/record ops. |
| `Purust.CodeGen.Bindings`<br>`src/Purust/CodeGen/Bindings.purs` | Emit | Emits top-level non-recursive/recursive bindings, TCO functions, and specialized companion workers. |
| `Purust.CodeGen.Expr`<br>`src/Purust/CodeGen/Expr.purs` | Emit | Main neutral-IR expression dispatcher tying `CodeGen.Expr.*` sub-emitters together. |
| `Purust.CodeGen.Expr.Helpers`<br>`src/Purust/CodeGen/Expr/Helpers.purs` | Emit | Shared helpers for expression boxing, cloning, borrowing, and branch emission. |
| `Purust.CodeGen.Expr.Apps`<br>`src/Purust/CodeGen/Expr/Apps.purs` | Emit | Expression-level application, constructor saturation, and record/array projection emitters. |
| `Purust.CodeGen.Expr.Effects`<br>`src/Purust/CodeGen/Expr/Effects.purs` | Emit | Expression-level `EffectBind`, `EffectPure`, and `EffectDefer` dispatch. |
| `Purust.CodeGen.Expr.Let`<br>`src/Purust/CodeGen/Expr/Let.purs` | Emit | Expression-level `Let` binding emission, scalar unboxing, and fusion dispatch. |
| `Purust.CodeGen.Expr.LetRec`<br>`src/Purust/CodeGen/Expr/LetRec.purs` | Emit | Expression-level local `LetRec` loops, TCO lowering, and recursive worker emission. |
| `Purust.CodeGen.Expr.Ops`<br>`src/Purust/CodeGen/Expr/Ops.purs` | Emit | Expression-level primitive operator, branch, and pattern-match emission. |
| `Purust.Emission`<br>`src/Purust/Emission.purs` | Emit | Parallel per-module Rust emission harness across compiler hosts. |
| `Purust.Threading`<br>`src/Purust/Threading.purs` | Emit | Rewrites emitted Rust and prelude sources between `Rc` and `--threaded` `Arc` / Tokio. |
| `Purust.Workspace`<br>`src/Purust/Workspace.purs` | Emit | Emits the standalone Cargo workspace manifest, crate files, FFI wiring, and `main.rs`. |

## Runtime and Collection Intrinsics

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.CodeGen.Prelude`<br>`src/Purust/CodeGen/Prelude.purs` | Runtime | Generates the `purust_core` crate (`Value`, `Func1`..`Func10`, `Record_*` structs, core traits). |
| `Purust.CodeGen.Prelude.Primitives`<br>`src/Purust/CodeGen/Prelude/Primitives.purs` | Runtime | Generates low-level numeric, string, formatting, and slice primitives inside `purust_core`. |
| `Purust.CodeGen.FfiRuntime`<br>`src/Purust/CodeGen/FfiRuntime.purs` | Runtime | Generates Level-B idiomatic FFI primitives in `purust_core` (`PurustExceptionError`, `Value` helpers, `CancelToken`, `purust_core::aff`). |
| `Purust.CodeGen.Traversals`<br>`src/Purust/CodeGen/Traversals.purs` | Runtime | Generates monomorphic typed array/range traversal kernels in `purust_core::typed`. |
| `Purust.ListIntrinsics`<br>`src/Purust/ListIntrinsics.purs` | Emit | Emits ABI-compatible native `Data.List` runtime helpers and fused call-site loops. |
| `Purust.MapIntrinsics`<br>`src/Purust/MapIntrinsics.purs` | Emit | Top-level facade combining AVL, linear, and flat `Data.Map`/`Data.Set` runtime helpers. |
| `Purust.MapIntrinsics.AvlCore`<br>`src/Purust/MapIntrinsics/AvlCore.purs` | Emit | Emits core AVL tree node layout, balancing, and Perceus in-place reuse primitives. |
| `Purust.MapIntrinsics.AvlOps`<br>`src/Purust/MapIntrinsics/AvlOps.purs` | Emit | Emits AVL lookup, insert, delete, alter, union, and traversal helpers. |
| `Purust.MapIntrinsics.FlatMaps`<br>`src/Purust/MapIntrinsics/FlatMaps.purs` | Emit | Emits flat `HashMap` / `HashSet` helpers for read-only integer and string maps. |
| `Purust.MapIntrinsics.LinearMaps`<br>`src/Purust/MapIntrinsics/LinearMaps.purs` | Emit | Emits small linear-scan and borrowed-key helpers for compact maps and sets. |
| `Purust.ModuleValues`<br>`src/Purust/ModuleValues.purs` | Runtime | Identifies eligible zero-arity module values and emits thread-local memoization cells. |
| `Purust.NativeArrays`<br>`src/Purust/NativeArrays.purs` | Runtime | Embedded Rust runtime helpers for native `Array` operations. |
| `Purust.RecordFields`<br>`src/Purust/RecordFields.purs` | Runtime | Embedded `RecordFields` and `SharedRecord` runtime backing dynamic records and `Foreign.Object`. |
| `Purust.Runtime`<br>`src/Purust/Runtime.purs` | Runtime | Writes embedded `perceus_ptr` runtime crates, microtask runner, and mtime-preserving files. |
| `Purust.Utf16`<br>`src/Purust/Utf16.purs` | Runtime | UTF-16 code-unit literal encoding and `purust_core` string/char boundary helpers. |
