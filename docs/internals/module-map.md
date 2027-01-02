# Module map

Every `.purs` module under `src/` has exactly one row below. Verified
automatically by `npm run check:docs` (`tools/check-docs.mjs`).

## Driver and CLI

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Main`<br>`src/Main.purs` | Driver | CLI entry point, pipeline orchestration, Cargo build invocation, and `--watch` dispatch. |
| `Main.Init`<br>`src/Main/Init.purs` | Driver | `purust init` starter project scaffolding (Spago manifest, PureScript entrypoint, and idiomatic Rust FFI starter). |
| `Main.Options`<br>`src/Main/Options.purs` | Driver | Command-line flag parsing, validation, and environment resolution for the compiler driver. |
| `Purust.CLI`<br>`src/Purust/CLI.purs` | Driver | Command-line flag parsing helpers and formatted usage text. |
| `Purust.Daemon`<br>`src/Purust/Daemon.purs` | Driver | Opt-in persistent Unix-socket build daemon, warm in-memory workspace cache, and idle lifecycle management. |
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
| `Purust.Cargo.Deps`<br>`src/Purust/Cargo/Deps.purs` | Emit | Built-in stdlib Cargo crate catalog, Rust FFI crate scanner, `Cargo.lock` sync, and workspace dependency resolution. |
| `Purust.Cargo.Toml`<br>`src/Purust/Cargo/Toml.purs` | Emit | Lightweight `Cargo.toml` parser and serializer for `[dependencies]`, `[workspace.dependencies]`, path rebasing, and `[patch.*]`. |
| `Purust.ForeignTypes`<br>`src/Purust/ForeignTypes.purs` | Host | Scans Rust FFI files for forwarded and unbound foreign type declarations. |

## Idiomatic Rust FFI

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.IdiomaticFfi`<br>`src/Purust/IdiomaticFfi.purs` | Emit | Public facade delegating idiomatic Rust FFI parsing and bridge synthesis to `Purust.Ffi.*`. |
| `Purust.Ffi.Lexer`<br>`src/Purust/Ffi/Lexer.purs` | Emit | Lightweight Rust token scanner for idiomatic `.rs` FFI files (attributes, comments, raw strings, literals). |
| `Purust.Ffi.TypeParser`<br>`src/Purust/Ffi/TypeParser.purs` | Emit | Rust type-expression AST (`RustTy`) and token-level parser for idiomatic FFI signatures. |
| `Purust.Ffi.Parser`<br>`src/Purust/Ffi/Parser.purs` | Emit | Parses `pub fn`, `pub async fn`, `pub const`, `pub struct`, generics, tuples, and export attributes from `.rs` FFI modules. |
| `Purust.Ffi.Types`<br>`src/Purust/Ffi/Types.purs` | Emit | PureScript type classifiers, record-struct field matching, and Rust type-alias/generic parameter resolution. |
| `Purust.Ffi.Handles`<br>`src/Purust/Ffi/Handles.purs` | Emit | Opaque handle mutability, synchronization (`RefCell`/`Mutex`), consumption analysis, and lock/aliasing helpers. |
| `Purust.Ffi.Json`<br>`src/Purust/Ffi/Json.purs` | Emit | Bridge helpers and inline conversion emitters for idiomatic `serde_json::Value` FFI boundaries. |
| `Purust.Ffi.Callbacks`<br>`src/Purust/Ffi/Callbacks.purs` | Emit | Callback and async microtask closure adaptation from PureScript functions to Rust `Fn` traits. |
| `Purust.Ffi.LegacyString`<br>`src/Purust/Ffi/LegacyString.purs` | Emit | Automatically bridges legacy `.rs` FFI definitions using `std::string::String` to `purust_core::PursString`. |
| `Purust.Ffi.Adapt`<br>`src/Purust/Ffi/Adapt.purs` | Emit | Parameter, callback, struct, tuple, zero-copy slice, and handle adaptation from PureScript ABI to Rust. |
| `Purust.Ffi.AdaptHelpers`<br>`src/Purust/Ffi/AdaptHelpers.purs` | Emit | Leaf parameter-adaptation helpers (strings, native bytes, zero-copy slices, `Cow`, `Vec`, and ABI boxing) for idiomatic FFI. |
| `Purust.Ffi.AdaptReturn`<br>`src/Purust/Ffi/AdaptReturn.purs` | Emit | Return value adaptation from idiomatic Rust types (`Result`, `Option`, `&[T]`, `Cow`, handles, structs) to PureScript ABI. |
| `Purust.Ffi.Bridge`<br>`src/Purust/Ffi/Bridge.purs` | Emit | Generates typed crate-root bridges (`Effect`, `EffectFnAff`, uncurried `FnN`, pure values) and arity diagnostics while keeping legacy `.rs` files verbatim. |

## Preparation and Whole-Program Analysis

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.Analysis.ASTCollector`<br>`src/Purust/Analysis/ASTCollector.purs` | Prepare | Collects record shapes and structural AST metadata from optimized modules. |
| `Purust.Build`<br>`src/Purust/Build.purs` | Optimize | Parallel module optimization and dependency-ordered build scheduling. |
| `Purust.EmitModule`<br>`src/Purust/EmitModule.purs` | Emit | Shared per-module Rust code generation, FFI adaptation, and PBO directive setup. |
| `Purust.Cache.Bin`<br>`src/Purust/Cache/Bin.purs` | Host | Binary wire primitives, ExprType DAG interning, sectioned cache I/O, and thread-safe runtime cache state. |
| `Purust.Cache.Driver`<br>`src/Purust/Cache/Driver.purs` | Driver | Observation-driven incremental native build driver coordinating lazy `mu`, early-cutoff PBO, and incremental workspace emission. |
| `Purust.Cache.ModuleSummary`<br>`src/Purust/Cache/ModuleSummary.purs` | Prepare | Per-module metadata extraction and Release global-invariance fingerprints for incremental cache hits. |
| `Purust.Cache.PostPbo`<br>`src/Purust/Cache/PostPbo.purs` | Driver | Whole-program post-PBO `Purlog.Demand` stage and incremental wake-up coordinator for cached Release builds. |
| `Purust.Cache.Store`<br>`src/Purust/Cache/Store.purs` | Host | Persistent native module cache preloading, prefix promotion, candidate validation, and parallel module storage. |
| `Purust.Cache.Wire`<br>`src/Purust/Cache/Wire.purs` | Host | Sectioned binary wire codecs for cached module metadata, Rust payloads, PBO implementations, and global state. |
| `Purust.Cache.Wire.Analysis`<br>`src/Purust/Cache/Wire/Analysis.purs` | Host | Binary wire codecs for PBO `BackendAnalysis`, `Usage`, `DataTypeMeta`, and `ExternImpl`. |
| `Purust.Cache.Wire.ExprType`<br>`src/Purust/Cache/Wire/ExprType.purs` | Host | Interned `ExprType` DAG binary encoder and decoder for native cache files. |
| `Purust.Cache.Wire.Primitives`<br>`src/Purust/Cache/Wire/Primitives.purs` | Host | Primitive binary wire combinators shared across native cache serializers. |
| `Purust.Cache.Wire.Syntax`<br>`src/Purust/Cache/Wire/Syntax.purs` | Host | Binary wire codec for `NeutralExpr` trees used by the native module cache. |
| `Purust.Cache.Wire.SyntaxOps`<br>`src/Purust/Cache/Wire/SyntaxOps.purs` | Host | Binary wire codecs for PBO accessors, operators, literals, effects, and binders. |
| `Purust.Cache.RoutingWire`<br>`src/Purust/Cache/RoutingWire.purs` | Host | Binary wire codecs and deterministic hashing for cross-module `PureFnInfo` summaries and compact `GpuExportMod` slices in `.purust-cache`. |
| `Purust.Parallel`<br>`src/Purust/Parallel.purs` | Host | Host-backed goroutine worker pools, futures, and parallel Effect map primitives. |
| `Purust.Analysis.ClassFields`<br>`src/Purust/Analysis/ClassFields.purs` | Prepare | Resolves superclass dictionary field layouts from TAST `classDecls`. |
| `Purust.DataLayout`<br>`src/Purust/DataLayout.purs` | Prepare | Classifies nullary value enums, boxed ADTs, and opaque foreign handle types. |
| `Purust.Dependencies`<br>`src/Purust/Dependencies.purs` | Prepare | Computes transitive module import graphs for crates and pruning. |
| `Purust.Analysis.LocalNames`<br>`src/Purust/Analysis/LocalNames.purs` | Prepare | Assigns deterministic collision-free local Rust variable names across nested scopes. |
| `Purust.Analysis.ModuleMetadata`<br>`src/Purust/Analysis/ModuleMetadata.purs` | Prepare | Builds global arities, class field tables, and record shape inventories across modules. |
| `Purust.Analysis.PurlogDemand`<br>`src/Purust/Analysis/PurlogDemand.purs` | Prepare | Whole-program release declaration reachability, export demand, and dead-declaration pruning backed by shared `Purlog.Demand`. |
| `Purust.Analysis.RecordLayouts`<br>`src/Purust/Analysis/RecordLayouts.purs` | Prepare | Whole-program uniform-scalar layout analysis for closed PureScript records with `DynamicRecord` widening fallback. |
| `Purust.Analysis.RecordLayoutKinds`<br>`src/Purust/Analysis/RecordLayoutKinds.purs` | Prepare | Field-kind types, physical layout bounds, and Rust boxing/unboxing templates for closed record layouts. |

## Optimization and Specialization Rewrites

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.Opt.AdtMonomorph`<br>`src/Purust/Opt/AdtMonomorph.purs` | Rewrite | Public entrypoint for module-closed polymorphic ADT monomorphization on CoreFn. |
| `Purust.Opt.AdtMonomorph.Collect`<br>`src/Purust/Opt/AdtMonomorph/Collect.purs` | Rewrite | Whole-program polymorphic ADT inventory, external-reference escape collection, and CoreFn type helpers. |
| `Purust.Opt.AdtMonomorph.Rewrite`<br>`src/Purust/Opt/AdtMonomorph/Rewrite.purs` | Rewrite | Per-module escape analysis, monomorphic ADT declaration synthesis, and CoreFn rewriting. |
| `Purust.Opt.ArenaRegion.Analysis`<br>`src/Purust/Opt/ArenaRegion/Analysis.purs` | Rewrite | Scoped bump-arena region specialization analysis for closed self-recursive ADTs, companions, and non-escaping regions. |
| `Purust.Opt.ArenaRegion.Emit`<br>`src/Purust/Opt/ArenaRegion/Emit.purs` | Emit | Rust code emission for scoped bump-arena ADT enums, `__arena` / `__arena_rc_in` companions, calls, and regions. |
| `Purust.Opt.ArenaRegion.Safety`<br>`src/Purust/Opt/ArenaRegion/Safety.purs` | Rewrite | Escape, expectation, allocation, and `rc_in` tail-call safety predicates for scoped bump-arena specialization. |
| `Purust.Opt.BalancedLoop`<br>`src/Purust/Opt/BalancedLoop.purs` | Rewrite | Entrypoint orchestrating balanced 2-child tree slab specialization for builders and closed read-only consumers. |
| `Purust.Opt.BalancedLoop.Types`<br>`src/Purust/Opt/BalancedLoop/Types.purs` | Rewrite | Shared specification and environment types for balanced binary-tree slab specialization. |
| `Purust.Opt.BalancedLoop.Analysis`<br>`src/Purust/Opt/BalancedLoop/Analysis.purs` | Rewrite | Recognizes balanced 2-child tree layouts, rebalancers, inserters, builders, and read-only consumers. |
| `Purust.Opt.BalancedLoop.Emit`<br>`src/Purust/Opt/BalancedLoop/Emit.purs` | Rewrite | Emits 512-node uninit slab structs, affinity 3-cell rotations, iterative builders, and slab consumers. |
| `Purust.Opt.CatamorphismFusion`<br>`src/Purust/Opt/CatamorphismFusion.purs` | Rewrite | General catamorphism-producer deforestation (hylomorphism fusion) replacing intermediate recursive ADTs with the consumer algebra. |
| `Purust.Opt.CatamorphismFusion.Analysis`<br>`src/Purust/Opt/CatamorphismFusion/Analysis.purs` | Rewrite | Consumer algebra recognition, carrier type analysis, and parameter-stripping eligibility for catamorphism fusion. |
| `Purust.Opt.CatamorphismFusion.Producer`<br>`src/Purust/Opt/CatamorphismFusion/Producer.purs` | Rewrite | Fixed-point producer and transformer family verification and fusion-plan construction for catamorphism fusion. |
| `Purust.Opt.CatamorphismFusion.Rewrite`<br>`src/Purust/Opt/CatamorphismFusion/Rewrite.purs` | Rewrite | Algebra-substituting producer and tree-transformer expression rewriter for catamorphism fusion. |
| `Purust.Opt.CatamorphismFusion.RewriteEnv`<br>`src/Purust/Opt/CatamorphismFusion/RewriteEnv.purs` | Rewrite | Mode/type inference, array traversal matchers, and branch-refinement helpers for catamorphism fusion rewriting. |
| `Purust.Opt.CatamorphismFusion.Sites`<br>`src/Purust/Opt/CatamorphismFusion/Sites.purs` | Rewrite | Call-site consumer body tracking and fusion rewriter for direct and wrapper-destructured catamorphism consumers. |
| `Purust.Analysis.ChildBranchPrinter`<br>`src/Purust/Analysis/ChildBranchPrinter.purs` | Emit | Emits Rust predicate helpers for post-call child-slot reuse guards. |
| `Purust.Opt.ClosureDefunc`<br>`src/Purust/Opt/ClosureDefunc.purs` | Rewrite | General Reynolds closure defunctionalization for closed module-private ADTs carrying unary function fields. |
| `Purust.Opt.ClosureDefunc.Rewrite`<br>`src/Purust/Opt/ClosureDefunc/Rewrite.purs` | Rewrite | Closed-world verification, closure-site collection, capture substitution, and apply-function synthesis for closure defunctionalization. |
| `Purust.Opt.ClosureDefunc.Subst`<br>`src/Purust/Opt/ClosureDefunc/Subst.purs` | Rewrite | Capture substitution and variable renaming helpers for closure defunctionalization. |
| `Purust.Analysis.ChildBranches`<br>`src/Purust/Analysis/ChildBranches.purs` | Rewrite | Analyzes branch guard paths to detect safe child-slot ADT reuse. |
| `Purust.Analysis.ChildCalls`<br>`src/Purust/Analysis/ChildCalls.purs` | Rewrite | Identifies closed constructor-returning recursive calls eligible for child-slot reuse. |
| `Purust.Analysis.ChildUpdates`<br>`src/Purust/Analysis/ChildUpdates.purs` | Rewrite | Plans in-place child-slot field updates on uniquely owned ADT nodes. |
| `Purust.Opt.DecoderSchemas`<br>`src/Purust/Opt/DecoderSchemas.purs` | Rewrite | Specializes typed JSON decoder schemas for fast object decoding. |
| `Purust.Opt.EndoWorkers`<br>`src/Purust/Opt/EndoWorkers.purs` | Rewrite | Detects strict endomorphism/closure-chain producers and emits defunctionalized flat loop workers. |
| `Purust.Opt.EqFoldBack`<br>`src/Purust/Opt/EqFoldBack.purs` | Rewrite | General equality fold-back pass lifting scalar equality checks out of intermediate structures into direct comparisons. |
| `Purust.Analysis.FieldPermutationPrinter`<br>`src/Purust/Analysis/FieldPermutationPrinter.purs` | Emit | Emits Rust in-place ADT field permutation helpers (e.g. RBTree rotations). |
| `Purust.Analysis.FieldPermutations`<br>`src/Purust/Analysis/FieldPermutations.purs` | Rewrite | Detects exclusive multi-node ADT rotations that can permute fields in place. |
| `Purust.Opt.FunctionFusion`<br>`src/Purust/Opt/FunctionFusion.purs` | Rewrite | Fuses counted function producers (`Data.Function.applyN` / repeated composition). |
| `Purust.Opt.FusedInlineStrLoop`<br>`src/Purust/Opt/FusedInlineStrLoop.purs` | Rewrite | Fuses inline character-by-character string construction loops into single-pass buffer emitters. |
| `Purust.Opt.GenericFusion`<br>`src/Purust/Opt/GenericFusion.purs` | Rewrite | Deforests `genericEq`, `genericCompare`, and `genericShow` directly into native ADT switches and module workers. |
| `Purust.Opt.IrHelpers`<br>`src/Purust/Opt/IrHelpers.purs` | Rewrite | Shared typed-IR wrapper stripping, arrow flattening, abstraction peeling, and binder-map helpers for optimization passes. |
| `Purust.Opt.LinearListFusion`<br>`src/Purust/Opt/LinearListFusion.purs` | Rewrite | General fusion of head-peel list transformers composed with range producers and strict left-fold consumers into zero-allocation loops. |
| `Purust.Opt.ListFusion`<br>`src/Purust/Opt/ListFusion.purs` | Rewrite | Fuses intermediate `Data.List` pipelines into direct loops. |
| `Purust.Opt.LocalSTArrayOpt`<br>`src/Purust/Opt/LocalSTArrayOpt.purs` | Rewrite | Promotes non-escaping local `STArray` allocations inside `ST.run` to unboxed stack-owned `Vec<T>` buffers. |
| `Purust.Opt.LoopInPlaceCompact`<br>`src/Purust/Opt/LoopInPlaceCompact.purs` | Rewrite | Lowers linear array compaction and filtering loops into in-place `Vec` compaction with a cold fallback when shared. |
| `Purust.Opt.LoopVecOpt`<br>`src/Purust/Opt/LoopVecOpt.purs` | Rewrite | Constant char-array lifting, callback-deforestable string-array producer detection, linear `Vec` accumulator analysis, and borrow-safe array indexing checks. |
| `Purust.Opt.Monomorphization`<br>`src/Purust/Opt/Monomorphization.purs` | Rewrite | Global polymorphic specialization pass for `--monomorphize`. |
| `Purust.Analysis.OwnedFields`<br>`src/Purust/Analysis/OwnedFields.purs` | Rewrite | Detects uniquely owned ADT field transfers to avoid redundant `Rc::clone`. |
| `Purust.Analysis.RecordBorrows`<br>`src/Purust/Analysis/RecordBorrows.purs` | Rewrite | Identifies read-only scalar record projections that can borrow without cloning. |
| `Purust.Opt.RecordScalarCalls`<br>`src/Purust/Opt/RecordScalarCalls.purs` | Rewrite | Summarizes scalar field dependencies for record-worker specialization. |
| `Purust.Opt.ProductLoopScalarization`<br>`src/Purust/Opt/ProductLoopScalarization.purs` | Rewrite | Scalarizes nested Tuple and closed Record product trees carried across top-level and local LetRec tail loops. |
| `Purust.Opt.PrivateArcAdts`<br>`src/Purust/Opt/PrivateArcAdts.purs` | Rewrite | Automatic module-private `Arc` promotion for pure recursive ADTs used in divide-and-conquer `ForkJoinRec` functions in non-threaded builds. |
| `Purust.Opt.ProductLoopScalarization.Compound`<br>`src/Purust/Opt/ProductLoopScalarization/Compound.purs` | Rewrite | Flattens compound Branch and rank-2 Church record-eliminator product producers inside scalarized tail loops. |
| `Purust.Opt.ProductLoopScalarization.Shape`<br>`src/Purust/Opt/ProductLoopScalarization/Shape.purs` | Rewrite | Product-tree shape analysis, projection, reconstruction, and IR helpers for product loop scalarization. |
| `Purust.Opt.ChurchElimOpt`<br>`src/Purust/Opt/ChurchElimOpt.purs` | Rewrite | Fuses Church/Boehm-Berarducci handler-record branches with module-local record eliminators. |
| `Purust.Opt.RecordScalarization`<br>`src/Purust/Opt/RecordScalarization.purs` | Rewrite | Scalarizes hot record-passing loops into flat scalar parameters. |
| `Purust.Analysis.RecordUpdates`<br>`src/Purust/Analysis/RecordUpdates.purs` | Rewrite | Plans in-place nested record updates when the base record is uniquely owned. |
| `Purust.Analysis.ReturnCells`<br>`src/Purust/Analysis/ReturnCells.purs` | Rewrite | Rewrites constructor returns to reuse a consumed caller cell (`__purust_cell`). |
| `Purust.Analysis.ReuseFields`<br>`src/Purust/Analysis/ReuseFields.purs` | Rewrite | Detects in-place scalar field updates on reused ADT cells. |
| `Purust.Analysis.ShareNullaries`<br>`src/Purust/Analysis/ShareNullaries.purs` | Rewrite | Shares and reuses nullary ADT constructor allocations within a binding. |
| `Purust.Opt.LocalSTArrayBorrow`<br>`src/Purust/Opt/LocalSTArrayBorrow.purs` | Rewrite | Borrowed frozen STArray analysis helpers extracted from `Purust.Opt.LocalSTArrayOpt`. |
| `Purust.Opt.STArrayOpt`<br>`src/Purust/Opt/STArrayOpt.purs` | Rewrite | General `STArray` optimization analysis (borrowed read-only `peek`, `peek`/`poke` swap fusion, unboxed `Maybe` effect returns). |
| `Purust.Opt.STCpBuilder`<br>`src/Purust/Opt/STCpBuilder.purs` | Rewrite | General `STArray CodePoint`/`Int` + `fromCodePointArray` fusion into stack-backed `PurustCpBuilder`. |
| `Purust.Opt.STStringBuilder`<br>`src/Purust/Opt/STStringBuilder.purs` | Rewrite | General `STArray String` + `joinWith` fusion into `&mut String` builders and push-only `__sb` workers. |
| `Purust.Opt.STStringBuilderCross`<br>`src/Purust/Opt/STStringBuilderCross.purs` | Rewrite | `STStringBuilder` worker analysis (mutual recursion, exact `discardsRet`, companion `otherStParams`) and cross-module export filtering. |
| `Purust.Opt.ScopedEnvMap`<br>`src/Purust/Opt/ScopedEnvMap.purs` | Rewrite | Detects self-recursive functions with non-escaping lexically scoped `Map String v` environments eligible for stack-trailed lowering. |
| `Purust.Opt.StateIdentityOps`<br>`src/Purust/Opt/StateIdentityOps.purs` | Emit | Specializes `Control.Monad.State.Trans` dictionaries instantiated on `Data.Identity` to avoid nested `Identity`/`ap` closures. |
| `Purust.Opt.StringInto`<br>`src/Purust/Opt/StringInto.purs` | Emit | Destination-passing string companions (`__into(&mut String)`) for zero-intermediate-allocation builders and right-append loops. |
| `Purust.Opt.StringIntoOpt`<br>`src/Purust/Opt/StringIntoOpt.purs` | Emit | Cross-module `StringInto` export discovery and speculative `Maybe String` `__opt_into` companions. |
| `Purust.Opt.StringLiteralEmit`<br>`src/Purust/Opt/StringLiteralEmit.purs` | Emit | Fast ASCII literal push emission (`String::push` and `purust_push_short_ascii`) avoiding `_platform_memmove` calls on short literals. |
| `Purust.Opt.TailStepOpt`<br>`src/Purust/Opt/TailStepOpt.purs` | Rewrite | Bounded case-of-known-constructor tail-step reduction and unboxed scalar-constructor fast-entry specialization for tail-recursive interpreter loops. |
| `Purust.Opt.TailStepOpt.Subst`<br>`src/Purust/Opt/TailStepOpt/Subst.purs` | Rewrite | Capture-avoiding beta-reduction, known-constructor simplification, and syntax traversal helpers for tail-step specialization. |
| `Purust.Opt.ThunkFusion`<br>`src/Purust/Opt/ThunkFusion.purs` | Rewrite | Eliminates redundant intermediate thunk allocations in producer pipelines. |
| `Purust.Opt.UnboxedRecState`<br>`src/Purust/Opt/UnboxedRecState.purs` | Rewrite | Unboxes closed mutable or threaded record states in recursive loops into flat local scalar and container bindings. |

## Code Generation (`Purust.CodeGen.*`)

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.CodeGen`<br>`src/Purust/CodeGen.purs` | Emit | Thin top-level orchestrator emitting module headers, ADT/class definitions, bindings, and worker exports. |
| `Purust.CodeGen.CompanionPruning`<br>`src/Purust/CodeGen/CompanionPruning.purs` | Emit | ASCII string-op relevance fixpoint and transitive dead private companion pruning for module emission. |
| `Purust.CodeGen.EnumFields`<br>`src/Purust/CodeGen/EnumFields.purs` | Emit | Classification and Rust codegen helpers for unboxed `pub enum` constructor fields (`Option<T>`, inline/boxed `Record_*`, boxed arrays). |
| `Purust.CodeGen.Types`<br>`src/Purust/CodeGen/Types.purs` | Emit | Shared codegen options, module/expression contexts (`ExprCtx`), and the `EmitExprFn` callback type. |
| `Purust.CodeGen.TypeRepr`<br>`src/Purust/CodeGen/TypeRepr.purs` | Emit | Public facade and host-accelerated naming FFI re-exporting `TypeRepr.*` modules. |
| `Purust.CodeGen.TypeRepr.Names`<br>`src/Purust/CodeGen/TypeRepr/Names.purs` | Emit | Identifier sanitization, Rust keyword escaping, crate/module path resolution, and record struct naming. |
| `Purust.CodeGen.TypeRepr.Render`<br>`src/Purust/CodeGen/TypeRepr/Render.purs` | Emit | PureScript-to-Rust type rendering, type-table compilation, and concrete scalar/record/ADT layout mapping. |
| `Purust.CodeGen.TypeRepr.Boxing`<br>`src/Purust/CodeGen/TypeRepr/Boxing.purs` | Emit | Boxing, unboxing, cloning, and type-coercion helpers between Rust representations and `Value`. |
| `Purust.CodeGen.TypeRepr.UnboxedRet`<br>`src/Purust/CodeGen/TypeRepr/UnboxedRet.purs` | Emit | Unboxed `Maybe`, `Either`, and `Tuple` return type analysis and companion return-value rendering. |
| `Purust.CodeGen.TypeRepr.STArray`<br>`src/Purust/CodeGen/TypeRepr/STArray.purs` | Emit | `STArray` and typed array element classification helpers for `Int32Array`/`NumberArray` lowering. |
| `Purust.CodeGen.TypeRepr.ExprUtils`<br>`src/Purust/CodeGen/TypeRepr/ExprUtils.purs` | Emit | Neutral-IR traversal, free-variable collection, wrapper stripping, and direct call-name utilities. |
| `Purust.CodeGen.TypeRepr.AlphaSubst`<br>`src/Purust/CodeGen/TypeRepr/AlphaSubst.purs` | Emit | Capture-avoiding variable substitution and alpha-renaming on `NeutralExpr`. |
| `Purust.CodeGen.TypeRepr.InlineJoin`<br>`src/Purust/CodeGen/TypeRepr/InlineJoin.purs` | Emit | Single-use join-point and local thunk inlining helpers on neutral IR. |
| `Purust.CodeGen.TypeRepr.InlineJoinCalls`<br>`src/Purust/CodeGen/TypeRepr/InlineJoinCalls.purs` | Emit | Multi-call join substitution and branch-application let pushing on neutral IR. |
| `Purust.CodeGen.TypeRepr.InlinePartialApp`<br>`src/Purust/CodeGen/TypeRepr/InlinePartialApp.purs` | Emit | Local partial-application eta-expansion and saturation helpers. |
| `Purust.CodeGen.TypeRepr.InlineCtorBranch`<br>`src/Purust/CodeGen/TypeRepr/InlineCtorBranch.purs` | Emit | Known-constructor branch beta-reduction and constructor-field inlining helpers. |
| `Purust.CodeGen.TypeRepr.Matchers`<br>`src/Purust/CodeGen/TypeRepr/Matchers.purs` | Emit | Structural matchers for `Maybe`, `Either`, `Tuple`, `Order`, `ST`, and standard-library calls. |
| `Purust.CodeGen.TypeRepr.StrBorrow`<br>`src/Purust/CodeGen/TypeRepr/StrBorrow.purs` | Emit | String-borrow eligibility and UTF-8/UTF-16 slice borrowing helpers. |
| `Purust.CodeGen.Loop.InvariantRecHoist`<br>`src/Purust/CodeGen/Loop/InvariantRecHoist.purs` | Emit | Hoists loop-invariant record constructions and field projections out of recursive loop bodies. |
| `Purust.CodeGen.Ir.Core`<br>`src/Purust/CodeGen/Ir/Core.purs` | Emit | Core neutral-IR predicates, binding/reference utilities, and re-export hub for `Ir.{Int32,TypeInfer,AltJoin,KeyOrd}`. |
| `Purust.CodeGen.Ir.Int32`<br>`src/Purust/CodeGen/Ir/Int32.purs` | Emit | 32-bit integer arithmetic, bitwise, shift, and overflow-checking IR matchers. |
| `Purust.CodeGen.Ir.TypeInfer`<br>`src/Purust/CodeGen/Ir/TypeInfer.purs` | Emit | Local neutral-IR expression type inference and refined concrete type resolution. |
| `Purust.CodeGen.Ir.AltJoin`<br>`src/Purust/CodeGen/Ir/AltJoin.purs` | Emit | Branch join-point, `Maybe`/`Either` alternative, and tail-branch return-shape helpers. |
| `Purust.CodeGen.Ir.KeyOrd`<br>`src/Purust/CodeGen/Ir/KeyOrd.purs` | Emit | Map/Set key-ordering dictionary classification (`Int`, `String`, `(Int, Int)`, composite keys). |
| `Purust.CodeGen.ReuseContextOps`<br>`src/Purust/CodeGen/ReuseContextOps.purs` | Emit | `ReuseContext` constructor, lookup, and scope-update helpers shared across codegen emitters. |
| `Purust.CodeGen.Ir.Analysis`<br>`src/Purust/CodeGen/Ir/Analysis.purs` | Emit | Local escape and reuse analysis hub re-exporting `Ir.{CountedLoop,FusedBranches,EffTailRec,UnboxedVars}`. |
| `Purust.CodeGen.Ir.CountedLoop`<br>`src/Purust/CodeGen/Ir/CountedLoop.purs` | Emit | Recognizes counted integer loops, range bounds, and induction-variable updates. |
| `Purust.CodeGen.Ir.FusedBranches`<br>`src/Purust/CodeGen/Ir/FusedBranches.purs` | Emit | Detects fusible branch expressions, comparison joins, and boolean-result patterns. |
| `Purust.CodeGen.Ir.EffTailRec`<br>`src/Purust/CodeGen/Ir/EffTailRec.purs` | Emit | Recognizes tail-recursive `Effect`/`ST` loops (`tailRecM`, `untilE`, `whileE`, `forE`). |
| `Purust.CodeGen.Ir.EffInlineLets`<br>`src/Purust/CodeGen/Ir/EffInlineLets.purs` | Emit | Local non-escaping `ST`/`Effect` helper inlining and alpha-renaming utilities. |
| `Purust.CodeGen.Ir.TailJoin`<br>`src/Purust/CodeGen/Ir/TailJoin.purs` | Emit | Analysis for tail-only unit join-point thunks (`let $s = \_ -> fb in cont`). |
| `Purust.CodeGen.Ir.UnboxedVars`<br>`src/Purust/CodeGen/Ir/UnboxedVars.purs` | Emit | Determines unboxed scalar, borrowed string, and unboxed container variable eligibility. |
| `Purust.CodeGen.Loop.TcoRecordParam`<br>`src/Purust/CodeGen/Loop/TcoRecordParam.purs` | Emit | Detects record parameters threaded through tail-recursive loops for scalarized local mutation. |
| `Purust.CodeGen.Ir.Simplify`<br>`src/Purust/CodeGen/Ir/Simplify.purs` | Emit | Pre-emission IR simplification helpers and re-export hub for `Ir.Simplify*` passes. |
| `Purust.CodeGen.Ir.SimplifyBranches`<br>`src/Purust/CodeGen/Ir/SimplifyBranches.purs` | Emit | Boxed ADT switch detection, branch constructor field hoisting, and dead record-base access rewriting. |
| `Purust.CodeGen.Ir.SimplifyWorkers`<br>`src/Purust/CodeGen/Ir/SimplifyWorkers.purs` | Emit | Branch eta-lifting and curried effect worker simplification. |
| `Purust.CodeGen.Ir.SimplifyRecords`<br>`src/Purust/CodeGen/Ir/SimplifyRecords.purs` | Emit | Virtual record let inlining, constructor let cleanup, and single-state traverse simplification. |
| `Purust.CodeGen.Ir.SimplifyLazy`<br>`src/Purust/CodeGen/Ir/SimplifyLazy.purs` | Emit | Inline `Lazy.defer`/`force` elimination and local constructor-helper let inlining. |
| `Purust.CodeGen.Expr.RecordHelperInline`<br>`src/Purust/CodeGen/Expr/RecordHelperInline.purs` | Emit | Inlines small record-transforming helpers to unlock scalarization, borrowing, and in-place record reuse. |
| `Purust.CodeGen.Array.Analysis`<br>`src/Purust/CodeGen/Array/Analysis.purs` | Emit | Facade re-exporting array view-loop, exception-effect, and `STArray` worker analysis modules. |
| `Purust.CodeGen.Array.ViewLoopAnalysis`<br>`src/Purust/CodeGen/Array/ViewLoopAnalysis.purs` | Emit | Recognizes array view/slice loops, scalar map/fold pipelines, and index-bounded traversal shapes. |
| `Purust.CodeGen.Array.ExnEffectAnalysis`<br>`src/Purust/CodeGen/Array/ExnEffectAnalysis.purs` | Emit | Analyzes effectful `Array`/exception loops and non-throwing fast paths for direct lowering. |
| `Purust.CodeGen.Array.STWorkerHelpers`<br>`src/Purust/CodeGen/Array/STWorkerHelpers.purs` | Emit | Shared `STArray` worker AST extraction, parameter-classification, and borrow helpers. |
| `Purust.CodeGen.Array.STWorkerAnalysis`<br>`src/Purust/CodeGen/Array/STWorkerAnalysis.purs` | Emit | Recognizes fusible `STArray` mutating loops, peek/poke workers, and local-buffer specializations. |
| `Purust.CodeGen.Expr.CtorHelperExpand`<br>`src/Purust/CodeGen/Expr/CtorHelperExpand.purs` | Emit | Expands thin constructor-wrapping helper functions inline to expose fusible array and ADT shapes. |
| `Purust.CodeGen.Array.IntSliceCaps`<br>`src/Purust/CodeGen/Array/IntSliceCaps.purs` | Emit | Detects bounded integer slice and range loop patterns for direct unchecked slice iteration. |
| `Purust.CodeGen.Array.RoutingTypes`<br>`src/Purust/CodeGen/Array/RoutingTypes.purs` | Emit | Shared cross-module purity, GPU closure, and routing-explanation types. |
| `Purust.CodeGen.Array.ExplainRouting`<br>`src/Purust/CodeGen/Array/ExplainRouting.purs` | Emit | `--explain-routing` diagnostics for CPU/GPU auto-routing decisions with zero cost when disabled. |
| `Purust.CodeGen.Array.ConstSliceOpt`<br>`src/Purust/CodeGen/Array/ConstSliceOpt.purs` | Emit | Static-slice constant CAF arrays, inline constant record CAFs, and non-escaping local literal array stack-promotion analysis. |
| `Purust.CodeGen.Array.FlatRecords`<br>`src/Purust/CodeGen/Array/FlatRecords.purs` | Emit | Flat unboxed `Array Record` codegen producing and consuming contiguous `Vec<Record_R>` buffers with in-place reuse. |
| `Purust.CodeGen.Array.FlatRecFns`<br>`src/Purust/CodeGen/Array/FlatRecFns.purs` | Emit | Closed-record function companions (`__flatrec`) for top-level non-recursive and TCO functions over stack-eligible closed records and read-only slices. |
| `Purust.CodeGen.Array.AutoPar`<br>`src/Purust/CodeGen/Array/AutoPar.purs` | Emit | Purity, `Send`/`Sync` capture eligibility, static cost estimation, and associative Int fold matching for 2-tier CPU auto-parallelism. |
| `Purust.CodeGen.Array.AutoParCaps`<br>`src/Purust/CodeGen/Array/AutoParCaps.purs` | Emit | Tier 2 CPU read-only flat-array capture analysis (`Array Int` -> `&[i32]`, `Array Number` -> `&[f64]`) and `par_map_range` wrappers. |
| `Purust.CodeGen.Array.AutoParFold`<br>`src/Purust/CodeGen/Array/AutoParFold.purs` | Emit | Associative 32-bit Int fold matching and Rust combine closures for 2-tier CPU auto-parallelism. |
| `Purust.CodeGen.Array.AutoParWrap`<br>`src/Purust/CodeGen/Array/AutoParWrap.purs` | Emit | Parallel slice/range Rust code wrappers and output array kind selection for 2-tier CPU auto-parallelism. |
| `Purust.CodeGen.Array.ParParallel`<br>`src/Purust/CodeGen/Array/ParParallel.purs` | Emit | Generic `Control.Parallel` pure fork-join lowering on `purust_par` for binary and N-ary `Applicative` expressions. |
| `Purust.CodeGen.Array.AutoGpu`<br>`src/Purust/CodeGen/Array/AutoGpu.purs` | Emit | 3-tier adaptive GPU WGSL kernel compilation and routing bridge via `Purwgsl.Kernel`. |
| `Purust.CodeGen.Array.AutoGpuCaps`<br>`src/Purust/CodeGen/Array/AutoGpuCaps.purs` | Emit | GPU/CPU codegen for zero-upload `map`/`mapWithIndex` over ranges and read-only `Array Int` storage-buffer captures. |
| `Purust.CodeGen.Array.AutoGpuClosure`<br>`src/Purust/CodeGen/Array/AutoGpuClosure.purs` | Emit | Transitive cross-module closure builder collecting upstream bindings, flat ADTs, and newtypes for `Purwgsl.Kernel` with cycle and size guards. |
| `Purust.CodeGen.Array.AutoGpuCompact`<br>`src/Purust/CodeGen/Array/AutoGpuCompact.purs` | Emit | 3-tier CPU/GPU routing for `Data.Array.filter` and `Data.Array.mapMaybe` via 2-pass order-preserving WGSL stream compaction. |
| `Purust.CodeGen.Array.AutoGpuFloat`<br>`src/Purust/CodeGen/Array/AutoGpuFloat.purs` | Emit | Conditional native `SHADER_F64` and explicit `Data.Float32` 3-tier CPU/GPU planning and Rust wrapper emission. |
| `Purust.CodeGen.Array.AutoGpuFusion`<br>`src/Purust/CodeGen/Array/AutoGpuFusion.purs` | Emit | Adjacent array intrinsic fusion and zero-overhead VRAM structural array operations via `purust_core::try_native_*`. |
| `Purust.CodeGen.Array.AutoGpuHist`<br>`src/Purust/CodeGen/Array/AutoGpuHist.purs` | Emit | 3-tier shared-memory atomic histograms across sequential `Vec`, parallel CPU thread-local merge, and WGSL workgroup atomics. |
| `Purust.CodeGen.Array.AutoGpuRecords`<br>`src/Purust/CodeGen/Array/AutoGpuRecords.purs` | Emit | 3-tier CPU/GPU routing for flat closed `Int`-field records in `map`/`mapWithIndex` and associative `foldl` over ranges. |
| `Purust.CodeGen.Array.AutoGpuTile`<br>`src/Purust/CodeGen/Array/AutoGpuTile.purs` | Emit | 64x64 register-tiled workgroup shared-memory WGSL MatMul detector and emitter for row-major integer matrix multiplication over ranges. |
| `Purust.CodeGen.Array.AutoGpuWords`<br>`src/Purust/CodeGen/Array/AutoGpuWords.purs` | Emit | Lazy VRAM residency (`GpuResidentWords`) for flat bit-exact `Array Record`, `Array (Tuple Int Int)`, and flat Product/Sum `Array Adt`. |
| `Purust.CodeGen.Array.AutoGpuZip`<br>`src/Purust/CodeGen/Array/AutoGpuZip.purs` | Emit | 3-tier CPU/GPU routing for `Data.Array.zipWith` and fused `foldl` over `zipWith`. |
| `Purust.CodeGen.Array.EmitScanl`<br>`src/Purust/CodeGen/Array/EmitScanl.purs` | Emit | 3-tier `Data.Array.scanl` emission across sequential unboxed, 2-pass parallel CPU, and Blelloch GPU scan for associative 32-bit Int monoids. |
| `Purust.CodeGen.List.Analysis`<br>`src/Purust/CodeGen/List/Analysis.purs` | Emit | Facade re-exporting stack-list and two-list queue fusion analysis modules. |
| `Purust.CodeGen.List.StackListAnalysis`<br>`src/Purust/CodeGen/List/StackListAnalysis.purs` | Emit | Recognizes stack-allocated `Data.List` builders, cons/nil matchers, and monomorphic list loops. |
| `Purust.CodeGen.List.TwoListQueueAnalysis`<br>`src/Purust/CodeGen/List/TwoListQueueAnalysis.purs` | Emit | Recognizes persistent two-list FIFO queue patterns eligible for `VecDeque` lowering. |
| `Purust.CodeGen.List.FilterAnalysis`<br>`src/Purust/CodeGen/List/FilterAnalysis.purs` | Emit | Recognizes fusible `Data.List` filter, partition, and span pipelines for direct loop lowering. |
| `Purust.CodeGen.Map.Analysis`<br>`src/Purust/CodeGen/Map/Analysis.purs` | Emit | Facade re-exporting fold, flat-map, and linear loop-map analysis modules. |
| `Purust.CodeGen.Map.FoldAnalysis`<br>`src/Purust/CodeGen/Map/FoldAnalysis.purs` | Emit | Map alter-option extraction, fold-step inlining, linear string-map checks, and tuple-map batch pattern matching. |
| `Purust.CodeGen.Map.FlatMapAnalysis`<br>`src/Purust/CodeGen/Map/FlatMapAnalysis.purs` | Emit | Recognizes read-only flat `HashMap`/`HashSet` let bindings eligible for direct flat-table lowering. |
| `Purust.CodeGen.Map.LinearAnalysis`<br>`src/Purust/CodeGen/Map/LinearAnalysis.purs` | Emit | Linear loop-map update detection, initialization emission, and flag-only tuple-map loop analysis. |
| `Purust.CodeGen.Map.RoAnalysis`<br>`src/Purust/CodeGen/Map/RoAnalysis.purs` | Emit | Detects read-only `Data.Map` and `Data.Set` bindings eligible for flat hash-table lowering and borrowed probes. |
| `Purust.CodeGen.Map.FindMinMax`<br>`src/Purust/CodeGen/Map/FindMinMax.purs` | Emit | Recognizes and lowers `Data.Map.findMin`/`findMax` and delete-min/max patterns directly onto CoW map operations. |
| `Purust.CodeGen.Map.ScalarRecLeaf`<br>`src/Purust/CodeGen/Map/ScalarRecLeaf.purs` | Emit | Specializes leaf projections and updates on scalar-valued records stored inside maps and loops. |
| `Purust.CodeGen.List.SpineFusion`<br>`src/Purust/CodeGen/List/SpineFusion.purs` | Emit | Deforests intermediate recursive ADT spines and list-like builders into direct accumulating loops. |
| `Purust.CodeGen.Expr.StrTemplateOpt`<br>`src/Purust/CodeGen/Expr/StrTemplateOpt.purs` | Emit | Recognizes constant-template string concatenations and emits direct pre-sized `String`/`PackedStr7` builders. |
| `Purust.CodeGen.Loop.Analysis`<br>`src/Purust/CodeGen/Loop/Analysis.purs` | Emit | Facade re-exporting ownership, scalar recursion, borrow, closed-cell, and unboxed-return loop analyses. |
| `Purust.CodeGen.Loop.Ownership`<br>`src/Purust/CodeGen/Loop/Ownership.purs` | Emit | Linearity, aliasing, and last-use ownership analysis for containers and ADTs across loop bodies. |
| `Purust.CodeGen.Loop.ScalarRec`<br>`src/Purust/CodeGen/Loop/ScalarRec.purs` | Emit | Scalar accumulator, induction-variable, and tail-recursive scalar-loop classification. |
| `Purust.CodeGen.Loop.BorrowFns`<br>`src/Purust/CodeGen/Loop/BorrowFns.purs` | Emit | Detects top-level and local recursive functions eligible for borrowed ADT/string parameters. |
| `Purust.CodeGen.Loop.ClosedCell`<br>`src/Purust/CodeGen/Loop/ClosedCell.purs` | Emit | Recognizes closed mutable cells, single-owner accumulators, and reusable loop state carriers. |
| `Purust.CodeGen.Loop.UnboxedRet`<br>`src/Purust/CodeGen/Loop/UnboxedRet.purs` | Emit | Analyzes recursive functions eligible for unboxed `Maybe`, `Either`, `Tuple`, and scalar return companions. |
| `Purust.CodeGen.Loop.CrossUnboxedRet`<br>`src/Purust/CodeGen/Loop/CrossUnboxedRet.purs` | Emit | Cross-module exported unboxed return (`pub fn <fn>__xunboxed`) analysis. |
| `Purust.CodeGen.Loop.ForkJoinRec`<br>`src/Purust/CodeGen/Loop/ForkJoinRec.purs` | Emit | Automatic pure divide-and-conquer fork-join recursion detector and dual `__fj_seq`/`__fj_par` emitter. |
| `Purust.CodeGen.Loop.ForkJoinRecGuard`<br>`src/Purust/CodeGen/Loop/ForkJoinRecGuard.purs` | Emit | Root-level O(1) and spine-depth granularity guards for `ForkJoinRec` divide-and-conquer functions. |
| `Purust.CodeGen.Loop.RcPborrow`<br>`src/Purust/CodeGen/Loop/RcPborrow.purs` | Emit | Read-only `Rc<T>` opaque-handle and ADT borrow specialization analysis propagated bottom-up from FFI `__pborrow` functions. |
| `Purust.CodeGen.Loop.UnboxedRecRet`<br>`src/Purust/CodeGen/Loop/UnboxedRecRet.purs` | Emit | Fixed-point analysis for module-local unboxed closed-record return companions. |
| `Purust.CodeGen.Loop.ValBorrowFns`<br>`src/Purust/CodeGen/Loop/ValBorrowFns.purs` | Emit | Whole-module `&Value` (`__vborrow`) specialization analysis. |
| `Purust.CodeGen.CompanionAnalysis`<br>`src/Purust/CodeGen/CompanionAnalysis.purs` | Emit | Analyzes recursive functions and call graphs for unboxed companion worker and scalar-accumulator eligibility. |
| `Purust.CodeGen.Expr.AbsEmit`<br>`src/Purust/CodeGen/Expr/AbsEmit.purs` | Emit | Emits Rust closures (`Func1`..`Func10`), capture lists, and curried function wrappers. |
| `Purust.CodeGen.Expr.AppEmit`<br>`src/Purust/CodeGen/Expr/AppEmit.purs` | Emit | Application emission orchestrator dispatching direct, borrowed, TCO, and curried calls. |
| `Purust.CodeGen.Expr.AppBorrowArgs`<br>`src/Purust/CodeGen/Expr/AppBorrowArgs.purs` | Emit | Borrowed string and ADT call-site argument lowering helpers. |
| `Purust.CodeGen.Expr.AppPreludeEmit`<br>`src/Purust/CodeGen/Expr/AppPreludeEmit.purs` | Emit | Direct lowering of standard Prelude `Ord`, `Eq`, `Semiring`, `Ring`, and local `Eq` dictionary calls. |
| `Purust.CodeGen.Expr.AppSpecialCalls`<br>`src/Purust/CodeGen/Expr/AppSpecialCalls.purs` | Emit | Specialized top-level call lowering for unboxed returns, HO companions, unboxed rec state, and TCO rec-val calls. |
| `Purust.CodeGen.Expr.AppTcoEmit`<br>`src/Purust/CodeGen/Expr/AppTcoEmit.purs` | Emit | Tail-call loop jump (`_tco_temp_*` / assignments) and direct local recursive worker call emission. |
| `Purust.CodeGen.Expr.ChurchDispatchEmit`<br>`src/Purust/CodeGen/Expr/ChurchDispatchEmit.purs` | Emit | Zero-allocation tag defunctionalization for rank-2 parametric Church/Boehm-Berarducci record eliminators. |
| `Purust.CodeGen.Effect.TraversalCallEmit`<br>`src/Purust/CodeGen/Effect/TraversalCallEmit.purs` | Emit | Emits direct calls into `purust_core::typed` monomorphic traversal kernels for arrays and ranges. |
| `Purust.CodeGen.Array.Emit`<br>`src/Purust/CodeGen/Array/Emit.purs` | Emit | Array intrinsic dispatcher delegating to basic, `mapMaybe`, unfold, traverse, fold, and sort emitters. |
| `Purust.CodeGen.Array.EmitBasic`<br>`src/Purust/CodeGen/Array/EmitBasic.purs` | Emit | Emits basic array intrinsics: `snoc`, `enumFromTo`, `unzip`, `map`/`mapWithIndex`, and `filter`. |
| `Purust.CodeGen.Array.EmitAnyAll`<br>`src/Purust/CodeGen/Array/EmitAnyAll.purs` | Emit | Emits short-circuiting `Data.Array.any` and `Data.Array.all` array intrinsics. |
| `Purust.CodeGen.Array.EmitConstTraverse`<br>`src/Purust/CodeGen/Array/EmitConstTraverse.purs` | Emit | Specializes `Const`-like `Applicative` array traversals into associative flat loops or exact balanced-tree folds. |
| `Purust.CodeGen.Array.EmitMapMaybe`<br>`src/Purust/CodeGen/Array/EmitMapMaybe.purs` | Emit | Emits `mapMaybe`, `bind`, `partition`, `span`, `zipWith`, `nub`, and structural array equality intrinsics. |
| `Purust.CodeGen.Array.EmitUnfold`<br>`src/Purust/CodeGen/Array/EmitUnfold.purs` | Emit | Emits `fromFoldable`, `unfoldr`, and partial `foldWithIndex` array intrinsics. |
| `Purust.CodeGen.Array.EmitFoldTypes`<br>`src/Purust/CodeGen/Array/EmitFoldTypes.purs` | Emit | Shared `FoldCtx` record passed across specialized `FoldArray` sub-emitters. |
| `Purust.CodeGen.Array.EmitFold`<br>`src/Purust/CodeGen/Array/EmitFold.purs` | Emit | `FoldArray` emitter dispatching specialized fold fusions via lazy fallbacks and scalar/latch fallback loops. |
| `Purust.CodeGen.Array.EmitFoldMapBatch`<br>`src/Purust/CodeGen/Array/EmitFoldMapBatch.purs` | Emit | Specialized `FoldArray` emitters for batch `Map` updates and defunctionalized closure-composition folds. |
| `Purust.CodeGen.Array.EmitFoldRecAcc`<br>`src/Purust/CodeGen/Array/EmitFoldRecAcc.purs` | Emit | Specialized `FoldArray` emitters for unboxed record accumulators, string streams, string concat, and `Map.toUnfoldable` folds. |
| `Purust.CodeGen.Array.EmitFoldVirtual`<br>`src/Purust/CodeGen/Array/EmitFoldVirtual.purs` | Emit | Specialized `FoldArray` emitter fusing virtual array producers (`range`, `map`, `filter`, `mapMaybe`, `zipWith`) into direct loops. |
| `Purust.CodeGen.Array.EmitSort`<br>`src/Purust/CodeGen/Array/EmitSort.purs` | Emit | Emits `foldMap`-to-`String`, `sort`, and `sortWith` array intrinsics. |
| `Purust.CodeGen.Array.TraverseEmit`<br>`src/Purust/CodeGen/Array/TraverseEmit.purs` | Emit | Emits specialized monomorphic array traversal, `mapMaybe`, and `STArray` effect loops. |
| `Purust.CodeGen.Array.EmitTraverseCow`<br>`src/Purust/CodeGen/Array/EmitTraverseCow.purs` | Emit | Pure-preflight copy-on-write in-place lowering for `Maybe` array traversals over boxed element arrays. |
| `Purust.CodeGen.Effect.Emit`<br>`src/Purust/CodeGen/Effect/Emit.purs` | Emit | Facade re-exporting ST counted loops, Ref/Effect loops, `TailRec`, `StateT` traverse, and `STArray` emitters. |
| `Purust.CodeGen.Effect.EmitCountedLoop`<br>`src/Purust/CodeGen/Effect/EmitCountedLoop.purs` | Emit | Emits counted integer `ST`/`Effect` loops with unboxed `STArray` slicing and affine index hoisting. |
| `Purust.CodeGen.Effect.EmitLoops`<br>`src/Purust/CodeGen/Effect/EmitLoops.purs` | Emit | Emits inline `Ref`/`STRef` modify operations, `whileE`/`untilE`/`forE` loops, scalar loop assignments, and pure `TailRec` loops. |
| `Purust.CodeGen.Effect.EmitTailRecStep`<br>`src/Purust/CodeGen/Effect/EmitTailRecStep.purs` | Emit | Emits `Effect`/`ST` `tailRecM` step bodies and detects monotonic `+1` integer range loops. |
| `Purust.CodeGen.Effect.EmitTailRec`<br>`src/Purust/CodeGen/Effect/EmitTailRec.purs` | Emit | Emits `Effect` and `ST` `tailRecM` loops with ref hoisting, scalarized record state, and monotonic range loops. |
| `Purust.CodeGen.Effect.EmitStateTraverse`<br>`src/Purust/CodeGen/Effect/EmitStateTraverse.purs` | Emit | Emits direct unboxed `StateT`/`Identity` traverse loops without intermediate `State` closure chains. |
| `Purust.CodeGen.Effect.EmitSTOps`<br>`src/Purust/CodeGen/Effect/EmitSTOps.purs` | Emit | Emits `STArray` poke expressions, specialized `STArray` worker calls, and discarded int-cell effects. |
| `Purust.CodeGen.Expr.CpsDefuncEmit`<br>`src/Purust/CodeGen/Expr/CpsDefuncEmit.purs` | Emit | Emits defunctionalized CPS and `Free` monad trampolines without heap closure chains. |
| `Purust.CodeGen.List.Emit`<br>`src/Purust/CodeGen/List/Emit.purs` | Emit | `Data.List` emission hub dispatching deforested producers, folds, and two-list queues. |
| `Purust.CodeGen.List.EmitProducer`<br>`src/Purust/CodeGen/List/EmitProducer.purs` | Emit | Emits deforested `Data.List` producers (`range`, `fromFoldable`, `map`, `filter`, `reverse`) into direct loops. |
| `Purust.CodeGen.List.EmitSpecialFolds`<br>`src/Purust/CodeGen/List/EmitSpecialFolds.purs` | Emit | Emits specialized `Data.List` consumers (`elem`, `find`, `any`, `all`, `concatMap`, `sortBy`, `groupBy`). |
| `Purust.CodeGen.List.EmitFolds`<br>`src/Purust/CodeGen/List/EmitFolds.purs` | Emit | Emits general fused `Data.List` `foldl`/`foldr` pipelines and transformed list call sites. |
| `Purust.CodeGen.List.EmitQueue`<br>`src/Purust/CodeGen/List/EmitQueue.purs` | Emit | Emits `VecDeque`-backed fast paths for recognized two-list queue operations. |
| `Purust.CodeGen.List.TrmcEmit`<br>`src/Purust/CodeGen/List/TrmcEmit.purs` | Emit | Emits tail-recursion-modulo-cons (TRMC) iterative builders for linear recursive ADT and list constructors. |
| `Purust.CodeGen.Map.Emit`<br>`src/Purust/CodeGen/Map/Emit.purs` | Emit | Facade re-exporting `Map`/`Set` intrinsic, string-map chain, scalarized fold-record, and flat-map emitters. |
| `Purust.CodeGen.Map.EmitStreams`<br>`src/Purust/CodeGen/Map/EmitStreams.purs` | Emit | `Map` key/comparator lowering, stream-to-`Vec`/`HashMap` emission, and map fold-call fusion helpers. |
| `Purust.CodeGen.Map.EmitBorrows`<br>`src/Purust/CodeGen/Map/EmitBorrows.purs` | Emit | Borrowed `Map` and borrowed `&str` projection helpers for `Data.Map` intrinsic emission. |
| `Purust.CodeGen.Map.EmitCalls`<br>`src/Purust/CodeGen/Map/EmitCalls.purs` | Emit | Dispatches specialized `Data.Map` and `Data.Set` intrinsic calls across CoW, flat, and linear map representations. |
| `Purust.CodeGen.Map.EmitAlterOps`<br>`src/Purust/CodeGen/Map/EmitAlterOps.purs` | Emit | Emits `Data.Map`/`Data.Set` `alter`, set-algebra, bulk construction, `pop`, and equality intrinsics. |
| `Purust.CodeGen.Map.EmitStringChain`<br>`src/Purust/CodeGen/Map/EmitStringChain.purs` | Emit | Linear string-keyed map key encoding, chained update loops, and fused leaf emitters. |
| `Purust.CodeGen.Map.EmitFoldRec`<br>`src/Purust/CodeGen/Map/EmitFoldRec.purs` | Emit | Emits scalarized record-accumulator folds over arrays with in-place map and collection fields. |
| `Purust.CodeGen.Map.EmitFlatMap`<br>`src/Purust/CodeGen/Map/EmitFlatMap.purs` | Emit | Emits flat `HashMap`/`HashSet` producer expressions for read-only map let bindings. |
| `Purust.CodeGen.Map.BatchEmit`<br>`src/Purust/CodeGen/Map/BatchEmit.purs` | Emit | Emits batched `Data.Map` and `Data.Set` bulk insert, union, and fold loops without intermediate allocations. |
| `Purust.CodeGen.Map.BatchStrInsert`<br>`src/Purust/CodeGen/Map/BatchStrInsert.purs` | Emit | Write-only string-keyed `Map.insert` batch accumulation across simple and nested array folds. |
| `Purust.CodeGen.Expr.PrimEmit`<br>`src/Purust/CodeGen/Expr/PrimEmit.purs` | Emit | Facade re-exporting primitive `Foreign.Object`, `Record`, `String`, `Ord`, and fused-Option emitters. |
| `Purust.CodeGen.Expr.ForeignObjEmit`<br>`src/Purust/CodeGen/Expr/ForeignObjEmit.purs` | Emit | `Foreign.Object` intrinsic call emission with borrowed keys and flat-map fast paths. |
| `Purust.CodeGen.Expr.RecordPrimEmit`<br>`src/Purust/CodeGen/Expr/RecordPrimEmit.purs` | Emit | `Record.Unsafe` and `Show`-Record intrinsic call emission. |
| `Purust.CodeGen.Expr.StringAppendEmit`<br>`src/Purust/CodeGen/Expr/StringAppendEmit.purs` | Emit | Pre-sized `String` and `StackStr` concatenation chain emission. |
| `Purust.CodeGen.Expr.FusedOptEmit`<br>`src/Purust/CodeGen/Expr/FusedOptEmit.purs` | Emit | Inline `Ord` comparator lowering and fused `Option`-producing call emission. |
| `Purust.CodeGen.Expr.StringIntrinsicEmit`<br>`src/Purust/CodeGen/Expr/StringIntrinsicEmit.purs` | Emit | String `CodeUnits`, `CodePoints`, `Regex`, and ASCII case intrinsic emission. |
| `Purust.CodeGen.Effect.ExceptionEmit`<br>`src/Purust/CodeGen/Effect/ExceptionEmit.purs` | Emit | Emits fast `Effect.Exception` throw, catch, and `try` lowering using `PurustExceptionError` and `Result` fast paths. |
| `Purust.CodeGen.Bindings`<br>`src/Purust/CodeGen/Bindings.purs` | Emit | Top-level binding group orchestrator coordinating function/value emission and Rust declaration rendering. |
| `Purust.CodeGen.Bindings.Companions`<br>`src/Purust/CodeGen/Bindings/Companions.purs` | Emit | Builds borrow/unboxed, higher-order, local `Eq` dictionary, and uncurried `FnN` top-level companions. |
| `Purust.CodeGen.Bindings.FnBody`<br>`src/Purust/CodeGen/Bindings/FnBody.purs` | Emit | Emits top-level function bodies (curried effect workers, TRMC/CPS, TCO loops, partial eta, fallback). |
| `Purust.CodeGen.BindingCompanions`<br>`src/Purust/CodeGen/BindingCompanions.purs` | Emit | Emits unboxed companion workers, scalarized record-param workers, and monomorphic entrypoints for top-level bindings. |
| `Purust.CodeGen.Expr`<br>`src/Purust/CodeGen/Expr.purs` | Emit | Main neutral-IR expression dispatcher tying `CodeGen.Expr.*` sub-emitters together. |
| `Purust.CodeGen.Expr.TypedArm`<br>`src/Purust/CodeGen/Expr/TypedArm.purs` | Emit | `Typed` expression arm emission (typed abstractions, class dictionary literals, and borrowed scalar reads). |
| `Purust.CodeGen.Expr.LocalLitEmit`<br>`src/Purust/CodeGen/Expr/LocalLitEmit.purs` | Emit | Local variable, scalar/array/record literal (with dead-cell reuse), variable, index, and effect-closure emission. |
| `Purust.CodeGen.Expr.Ctors`<br>`src/Purust/CodeGen/Expr/Ctors.purs` | Emit | Expression-level ADT constructor emission, nullary singleton sharing, and Perceus reuse-cell placement. |
| `Purust.CodeGen.Expr.Helpers`<br>`src/Purust/CodeGen/Expr/Helpers.purs` | Emit | Shared helpers for expression boxing, cloning, borrowing, and branch emission. |
| `Purust.CodeGen.Expr.Apps`<br>`src/Purust/CodeGen/Expr/Apps.purs` | Emit | Expression-level application, constructor saturation, and record/array projection emitters. |
| `Purust.CodeGen.Expr.AppSpecial`<br>`src/Purust/CodeGen/Expr/AppSpecial.purs` | Emit | Specialized `Data.Lazy` (`defer`/`force`) and inline/deferred `ST`/`Effect` loop application emitters. |
| `Purust.CodeGen.Expr.UncurriedApps`<br>`src/Purust/CodeGen/Expr/UncurriedApps.purs` | Emit | Expression-level `FnN` and `EffectFnN` uncurried application emission and arity specialization. |
| `Purust.CodeGen.Expr.Effects`<br>`src/Purust/CodeGen/Expr/Effects.purs` | Emit | Expression-level `EffectBind`, `EffectPure`, and `EffectDefer` dispatch. |
| `Purust.CodeGen.Expr.EffectRefs`<br>`src/Purust/CodeGen/Expr/EffectRefs.purs` | Emit | Expression-level primitive `STRef` `new`/`read`/`write` effect emission. |
| `Purust.CodeGen.Expr.Let`<br>`src/Purust/CodeGen/Expr/Let.purs` | Emit | Flat `Let`-binding dispatcher coordinating fused lookup, branch, chain, and unboxed let lowering. |
| `Purust.CodeGen.Expr.LetFlatChain`<br>`src/Purust/CodeGen/Expr/LetFlatChain.purs` | Emit | Flat let-chain collapsing and fused flat-map, list-fold, two-list queue pop, and alt-join TCO let emitters. |
| `Purust.CodeGen.Expr.LetScope`<br>`src/Purust/CodeGen/Expr/LetScope.purs` | Emit | Scope-preserving `Let` floating and narrowing transformations for direct lambda lowering and Perceus reuse. |
| `Purust.CodeGen.Expr.LetTailJoin`<br>`src/Purust/CodeGen/Expr/LetTailJoin.purs` | Emit | Zero-cost labeled-block lowering for tail-only unit join-point thunks emitted for pattern guards. |
| `Purust.CodeGen.Expr.LetMapLookup`<br>`src/Purust/CodeGen/Expr/LetMapLookup.purs` | Emit | Fused `Map.lookup` let-branch recognition and emission across borrowed, linear, flat, and alter paths. |
| `Purust.CodeGen.Expr.LetMapAlter`<br>`src/Purust/CodeGen/Expr/LetMapAlter.purs` | Emit | Single-traversal in-place `Map` update fusion (Pattern A, B-Urec, B, and B2) for fused `Map.lookup` lets. |
| `Purust.CodeGen.Expr.LetUnboxed`<br>`src/Purust/CodeGen/Expr/LetUnboxed.purs` | Emit | String-slice, unboxed, borrowed-ADT, and direct-record let-binding lowering. |
| `Purust.CodeGen.Expr.LetUnboxedPrep`<br>`src/Purust/CodeGen/Expr/LetUnboxedPrep.purs` | Emit | Let-binding reuse shadowing, dead-cell ownership transfers, and linear-map/queue let lowering. |
| `Purust.CodeGen.Expr.LetOptBranch`<br>`src/Purust/CodeGen/Expr/LetOptBranch.purs` | Emit | Expression-level `Let` fast-path emission for unboxed `Maybe`/`Either` bindings, borrowed `Foreign.Object` lookups, and scalar unwrapping. |
| `Purust.CodeGen.Expr.LetFusedBranches`<br>`src/Purust/CodeGen/Expr/LetFusedBranches.purs` | Emit | Expression-level `Let` branch emission for fused collection folds, inline string loops, and read-only map lookups. |
| `Purust.CodeGen.Expr.LetRec`<br>`src/Purust/CodeGen/Expr/LetRec.purs` | Emit | Expression-level local `LetRec` dispatcher for singleton/group loops and general recursive bindings. |
| `Purust.CodeGen.Expr.LetRecRefine`<br>`src/Purust/CodeGen/Expr/LetRecRefine.purs` | Emit | Local `LetRec` worker type refinement, ADT borrow analysis, cyclic view loops, and strided `i32` loops. |
| `Purust.CodeGen.Expr.LetRecFoldEmit`<br>`src/Purust/CodeGen/Expr/LetRecFoldEmit.purs` | Emit | Specialized map-fold worker and direct entry call emission for local `LetRec` loops. |
| `Purust.CodeGen.Expr.LetRecGeneral`<br>`src/Purust/CodeGen/Expr/LetRecGeneral.purs` | Emit | General thunk-based `LetRec` emission and inlined `Map.mapValues` `LetRec` emitter. |
| `Purust.CodeGen.Expr.LetRecGroup`<br>`src/Purust/CodeGen/Expr/LetRecGroup.purs` | Emit | Expression-level direct mutually recursive `LetRec` group emission and worker lifting. |
| `Purust.CodeGen.Expr.LetRecStWorker`<br>`src/Purust/CodeGen/Expr/LetRecStWorker.purs` | Emit | `STArray` worker companion emission for direct local `LetRec` groups. |
| `Purust.CodeGen.Expr.Ops`<br>`src/Purust/CodeGen/Expr/Ops.purs` | Emit | Facade re-exporting record update, branch, and unary/binary primitive operator emitters. |
| `Purust.CodeGen.Expr.Update`<br>`src/Purust/CodeGen/Expr/Update.purs` | Emit | Record update arm emission (unboxed record state and in-place closed-record reuse). |
| `Purust.CodeGen.Expr.Branch`<br>`src/Purust/CodeGen/Expr/Branch.purs` | Emit | Conditional branch and boxed ADT switch emission. |
| `Purust.CodeGen.Expr.PrimOp1`<br>`src/Purust/CodeGen/Expr/PrimOp1.purs` | Emit | Unary primitive operator emission (numeric, boolean, tag, and string checks). |
| `Purust.CodeGen.Expr.PrimOp2`<br>`src/Purust/CodeGen/Expr/PrimOp2.purs` | Emit | Binary primitive operator emission (arithmetic, comparisons, bitwise, and array/string ops). |
| `Purust.CodeGen.Expr.Accessors`<br>`src/Purust/CodeGen/Expr/Accessors.purs` | Emit | Expression-level record field access, update, and projection emitters with borrowed scalar fast paths. |
| `Purust.CodeGen.Array.STByteSafe`<br>`src/Purust/CodeGen/Array/STByteSafe.purs` | Emit | Static byte-range (`0..=255`) proofs for `STArray Int` writes, STWorker byte companions, and `PurustSTBuf::Bytes` helpers. |
| `Purust.CodeGen.Array.STWorkerCross`<br>`src/Purust/CodeGen/Array/STWorkerCross.purs` | Emit | Cross-module `STArray` worker computation, safe export filtering, and synced `DirectEffFnInfo` borrowed-ref analysis. |
| `Purust.CodeGen.Effect.RefBorrowEmit`<br>`src/Purust/CodeGen/Effect/RefBorrowEmit.purs` | Emit | Zero-clone closed-record field borrow helpers and unboxed scalar `STRef`/`Ref` read/write emission. |
| `Purust.CodeGen.Expr.AppBorrowDirect`<br>`src/Purust/CodeGen/Expr/AppBorrowDirect.purs` | Emit | Direct zero-clone `&T` argument lowering for `__pborrow` and `__vborrow` calls. |
| `Purust.CodeGen.Expr.ArrayBorrow`<br>`src/Purust/CodeGen/Expr/ArrayBorrow.purs` | Emit | Zero-clone array borrowing from ADT constructor fields (`GetCtorField`). |
| `Purust.CodeGen.Expr.BitPatternOpt`<br>`src/Purust/CodeGen/Expr/BitPatternOpt.purs` | Emit | General 32-bit bitwise/algebraic pattern fusion (split-16 multiply, BCE-proven 4-byte LE loads, 8-byte mismatch scans). |
| `Purust.CodeGen.Expr.EffectClosureEmit`<br>`src/Purust/CodeGen/Expr/EffectClosureEmit.purs` | Emit | Effect closure (`emitEffectClosure`) emission with fast typed-capture cloning. |
| `Purust.CodeGen.Expr.LetBorrow`<br>`src/Purust/CodeGen/Expr/LetBorrow.purs` | Emit | Zero-clone borrowed `&Adt` and `&Value` let-binding lowering for aliases, borrowed-ADT fields, and `unsafeIndex` reads. |
| `Purust.CodeGen.Expr.StringIntoCall`<br>`src/Purust/CodeGen/Expr/StringIntoCall.purs` | Emit | `StringInto` companion call emission (`tryEmitStringIntoCall`) with zero-copy borrowed arguments. |
| `Purust.CodeGen.Loop.EffBorrow`<br>`src/Purust/CodeGen/Loop/EffBorrow.purs` | Emit | General `&Value` (`borrowedRefParams`) inference for `DirectEffFnInfo` (`__eff_rb`) and `STWorkerSpec` (`__st`). |
| `Purust.CodeGen.Loop.SliceBceAnalysis`<br>`src/Purust/CodeGen/Loop/SliceBceAnalysis.purs` | Emit | Sound index offset, static-range, and alias analysis for pre-loop slice bounds-check elision. |
| `Purust.CodeGen.Loop.SliceBceByteCopy`<br>`src/Purust/CodeGen/Loop/SliceBceByteCopy.purs` | Emit | `ST.for` byte bulk-copy (`copy_from_slice`/`copy_within`/word chunks) and constant-byte fill recognizers for `STArrByte`/`STArrByteGuard`. |
| `Purust.CodeGen.Loop.SliceBceEffectEmit`<br>`src/Purust/CodeGen/Loop/SliceBceEffectEmit.purs` | Emit | Pre-loop slice bounds-check elision emitters for `ST.for` and `ST.while` loops. |
| `Purust.CodeGen.Loop.SliceBceEmit`<br>`src/Purust/CodeGen/Loop/SliceBceEmit.purs` | Emit | Pre-loop slice bounds-check elision guard builder and pure TCO emitter. |
| `Purust.CodeGen.Loop.SliceForwardFns`<br>`src/Purust/CodeGen/Loop/SliceForwardFns.purs` | Emit | Intra-module `&[u8]`/`&[i32]`/`&[f64]` slice parameter forwarding analysis (`__sl` companions via `PurustIntSlice`). |
| `Purust.Emission`<br>`src/Purust/Emission.purs` | Emit | Parallel per-module Rust emission harness across compiler hosts. |
| `Purust.PerceusLowering`<br>`src/Purust/PerceusLowering.purs` | Emit | Computes which generated ADTs and dictionaries can safely use `PerceusPtr` in threaded workspaces while preserving FFI `Arc` compatibility. |
| `Purust.Threading`<br>`src/Purust/Threading.purs` | Emit | Detects reachable async/threaded modules or FFI and rewrites emitted Rust and prelude sources between `Rc`, `PerceusPtr`, and `Arc` / Tokio. |
| `Purust.Threading.Reachability`<br>`src/Purust/Threading/Reachability.purs` | Emit | Value-binding and FFI-item reachability analysis for automatic `--threaded` detection and single-threaded dead FFI pruning. |
| `Purust.Workspace`<br>`src/Purust/Workspace.purs` | Emit | Emits the standalone Cargo workspace manifest, crate files, FFI wiring, and `main.rs` or `lib.rs`. |
| `Purust.Workspace.Grouping`<br>`src/Purust/Workspace/Grouping.purs` | Emit | Partitions large module DAGs into shallow acyclic Cargo crate groups with persistent incremental stability and zero-rewrite submodule headers. |
| `Purust.Workspace.Library`<br>`src/Purust/Workspace/Library.purs` | Emit | Renders the root `Cargo.toml` and `src/lib.rs` entry crate for embeddable `--lib` workspaces without `main()` or a global allocator. |

## Runtime and Collection Intrinsics

| Module | Phase | Responsibility |
| --- | --- | --- |
| `Purust.CodeGen.Prelude`<br>`src/Purust/CodeGen/Prelude.purs` | Runtime | Top-level `purust_core` crate assembler combining `Prelude.*` runtime template sections. |
| `Purust.CodeGen.Prelude.Arena`<br>`src/Purust/CodeGen/Prelude/Arena.purs` | Runtime | Emits the chunked scoped `TypedArena<T>` bump allocator into `purust_core`. |
| `Purust.CodeGen.Prelude.Records`<br>`src/Purust/CodeGen/Prelude/Records.purs` | Runtime | Generates typed `Record_*` structs, `Func1`..`Func12` closures, and `RecordA` dynamic-record helpers in `purust_core`. |
| `Purust.CodeGen.Prelude.RecordSetMat`<br>`src/Purust/CodeGen/Prelude/RecordSetMat.purs` | Runtime | Generates record `materialize` and `set_*` methods for `purust_core::Value`. |
| `Purust.CodeGen.Prelude.RecordDescRuntime`<br>`src/Purust/CodeGen/Prelude/RecordDescRuntime.purs` | Runtime | Generates data-driven `RecordFieldDesc` vtable and materialization runtime helpers in `purust_core`. |
| `Purust.CodeGen.Prelude.ValueImpl`<br>`src/Purust/CodeGen/Prelude/ValueImpl.purs` | Runtime | Generates the core `Value` enum, unwrapper methods, `Debug`/`PartialEq`/`Display`, and `Thunk` helpers in `purust_core`. |
| `Purust.CodeGen.Prelude.ValueClassImpl`<br>`src/Purust/CodeGen/Prelude/ValueClassImpl.purs` | Runtime | Generates class, Perceus, and Bytes `impl Value` methods for `purust_core`. |
| `Purust.CodeGen.Prelude.ExternalFfiUpgrade`<br>`src/Purust/CodeGen/Prelude/ExternalFfiUpgrade.purs` | Runtime | Transparent `Value::ByteArray` and `PurustSTBuf::Bytes` upgrades for external FFI crates. |
| `Purust.CodeGen.Prelude.FloatFormat`<br>`src/Purust/CodeGen/Prelude/FloatFormat.purs` | Runtime | Zero-dependency Ryu d2s IEEE-754 f64 shortest-decimal formatter for `purust_show_number_into`. |
| `Purust.CodeGen.Prelude.IntSlice`<br>`src/Purust/CodeGen/Prelude/IntSlice.purs` | Runtime | Compact `Value::ByteArray` helpers and sealed `PurustIntSlice` monomorphization trait for `purust_core`. |
| `Purust.CodeGen.Prelude.STArrayFfi`<br>`src/Purust/CodeGen/Prelude/STArrayFfi.purs` | Runtime | Upgraded `Data.Array.ST` FFI runtime with compact `PurustSTBuf::Bytes(Vec<u8>)` and `SharedBytes`. |
| `Purust.CodeGen.Prelude.STArrayFfiOps`<br>`src/Purust/CodeGen/Prelude/STArrayFfiOps.purs` | Runtime | Mutation, splice, sort, and assoc-array operations for upgraded `Data.Array.ST` FFI. |
| `Purust.CodeGen.Prelude.StringCodePoints`<br>`src/Purust/CodeGen/Prelude/StringCodePoints.purs` | Runtime | Fast unboxed CodePoints array conversion and `joinWith` runtime helpers for `purust_core`. |
| `Purust.CodeGen.Prelude.FastExn`<br>`src/Purust/CodeGen/Prelude/FastExn.purs` | Runtime | Generates fast exception (`fast_exn`) and Church-dispatch (`church_dispatch`) runtime helpers in `purust_core`. |
| `Purust.CodeGen.Prelude.ArrayShow`<br>`src/Purust/CodeGen/Prelude/ArrayShow.purs` | Runtime | Generates typed `Int32Array`/`NumberArray` runtime helpers and `Show` formatting kernels in `purust_core`. |
| `Purust.CodeGen.Prelude.PerceusAdt`<br>`src/Purust/CodeGen/Prelude/PerceusAdt.purs` | Runtime | Generates `PurustPerceus`, `PurustFreeze`, `PurustBoxedType`, and `PurustBoxable` runtime glue inside `purust_core`. |
| `Purust.CodeGen.Prelude.Primitives`<br>`src/Purust/CodeGen/Prelude/Primitives.purs` | Runtime | Generates low-level numeric, string, formatting, and slice primitives inside `purust_core`. |
| `Purust.CodeGen.Prelude.BoxedArrayOps`<br>`src/Purust/CodeGen/Prelude/BoxedArrayOps.purs` | Runtime | Generates shared non-generic boxed array map, filter, foreach, any, and all helpers inside `purust_core`. |
| `Purust.CodeGen.Prelude.PursString`<br>`src/Purust/CodeGen/Prelude/PursString.purs` | Runtime | Generates the 16-byte immutable `PursString` runtime (SSO, static literals, O(1) zero-copy slicing, cached ASCII/unshifted flags, and COW append) inside `purust_core`. |
| `Purust.CodeGen.Prelude.PursStringTraits`<br>`src/Purust/CodeGen/Prelude/PursStringTraits.purs` | Runtime | Trait implementations (`Eq`, `Ord`, `Hash`, `Display`, `From`), fast lexicographical comparison, and ASCII helpers for `PursString`. |
| `Purust.CodeGen.Prelude.StackStrings`<br>`src/Purust/CodeGen/Prelude/StackStrings.purs` | Runtime | Generates stack-allocated `StackStr` and `PackedStr7` compact string types inside `purust_core`. |
| `Purust.CodeGen.Prelude.FfiRuntime`<br>`src/Purust/CodeGen/Prelude/FfiRuntime.purs` | Runtime | Generates Level-B idiomatic FFI primitives in `purust_core` (`PurustExceptionError`, `Value` helpers, `CancelToken`, `purust_core::aff`). |
| `Purust.CodeGen.Prelude.StringSearch`<br>`src/Purust/CodeGen/Prelude/StringSearch.purs` | Runtime | Static Rust runtime helpers for UTF-16 string search (`indexOf`, `indexOf'`, `lastIndexOf`, `lastIndexOf'`). |
| `Purust.CodeGen.Prelude.Parallel`<br>`src/Purust/CodeGen/Prelude/Parallel.purs` | Runtime | Lazy persistent CPU thread-pool runtime (`purust_par`) emitted into `purust_core`. |
| `Purust.CodeGen.Prelude.ParallelForkJoin`<br>`src/Purust/CodeGen/Prelude/ParallelForkJoin.purs` | Runtime | P-core detection and re-entrant work-stealing fork-join runtime (`par_join`, `par_join_rec`, `fj_depth_cutoff`) appended to `purust_par`. |
| `Purust.CodeGen.Prelude.ParallelRange`<br>`src/Purust/CodeGen/Prelude/ParallelRange.purs` | Runtime | Range parallel map and read-only flat-slice capture extractors appended to `purust_par`. |
| `Purust.CodeGen.Prelude.GpuRuntime`<br>`src/Purust/CodeGen/Prelude/GpuRuntime.purs` | Runtime | Conditional `purust_gpu` runtime crate source emitted only when a workspace contains GPU kernels. |
| `Purust.CodeGen.Prelude.GpuRuntimeCaps`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeCaps.purs` | Runtime | GPU runtime helpers for zero-upload `map (range)` and read-only `Array Int` capture bindings with VRAM reuse. |
| `Purust.CodeGen.Prelude.GpuRuntimeFloat`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeFloat.purs` | Runtime | GPU runtime helpers for staging readback pool, hardware cost calibration, `SHADER_F64`, and `Data.Float32` VRAM-resident and tiled MatMul dispatchers. |
| `Purust.CodeGen.Prelude.GpuRuntimeOps`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeOps.purs` | Runtime | GPU runtime operations for zero-copy resident `zipWith`, fused `foldl (zipWith)`, compaction, Blelloch scan, and histograms. |
| `Purust.CodeGen.Prelude.GpuRuntimeRecords`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeRecords.purs` | Runtime | Flat-Int-record GPU runtime helpers appended to `purust_gpu`. |
| `Purust.CodeGen.Prelude.GpuRuntimeResident`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeResident.purs` | Runtime | Resident GPU `i32` array backing, lazy materialization, and chained dispatch helpers for `purust_gpu`. |
| `Purust.CodeGen.Prelude.GpuRuntimeStruct`<br>`src/Purust/CodeGen/Prelude/GpuRuntimeStruct.purs` | Runtime | VRAM-resident structural array operations (`slice`/`take`/`drop`, `reverse`, `concat`/`append`) preserving zero-readback residency. |
| `Purust.CodeGen.Effect.Traversals`<br>`src/Purust/CodeGen/Effect/Traversals.purs` | Runtime | Generates monomorphic typed array/range traversal kernels in `purust_core::typed`. |
| `Purust.ListIntrinsics`<br>`src/Purust/ListIntrinsics.purs` | Emit | Facade re-exporting `Data.List` intrinsic matching, TCO producer/consumer analysis, and native Rust runtime helpers. |
| `Purust.ListIntrinsics.Match`<br>`src/Purust/ListIntrinsics/Match.purs` | Emit | `Data.List` intrinsic types, standard-list guards, call matchers, and map/filter transform peeling. |
| `Purust.ListIntrinsics.TcoAnalysis`<br>`src/Purust/ListIntrinsics/TcoAnalysis.purs` | Emit | Recognizes tail-recursive `Cons`-accumulator producers and `List`-destructuring consumers for fusion. |
| `Purust.ListIntrinsics.Runtime`<br>`src/Purust/ListIntrinsics/Runtime.purs` | Emit | ABI-compatible native Rust `Data.List` runtime helpers and binding overrides. |
| `Purust.MapIntrinsics`<br>`src/Purust/MapIntrinsics.purs` | Emit | Top-level facade combining AVL, linear, and flat `Data.Map`/`Data.Set` runtime helpers. |
| `Purust.MapIntrinsics.AvlCore`<br>`src/Purust/MapIntrinsics/AvlCore.purs` | Emit | Emits core AVL tree node layout, rebalancing, join/split, lookup, member, and insert primitives. |
| `Purust.MapIntrinsics.AvlMutate`<br>`src/Purust/MapIntrinsics/AvlMutate.purs` | Emit | Emits AVL in-place `insertWith`, `insert-keep-left`, and `delete` runtime helpers. |
| `Purust.MapIntrinsics.AvlAlter`<br>`src/Purust/MapIntrinsics/AvlAlter.purs` | Emit | Emits AVL `alter`, `insert_if_absent`, flatten, sorted-slice builder, and iterator runtime helpers. |
| `Purust.MapIntrinsics.AvlOps`<br>`src/Purust/MapIntrinsics/AvlOps.purs` | Emit | Emits AVL union, intersection, difference, filter, and array-to-map/set runtime helpers. |
| `Purust.MapIntrinsics.AvlVecOps`<br>`src/Purust/MapIntrinsics/AvlVecOps.purs` | Emit | Emits AVL sorted-vector merge, fold, and array-conversion runtime helpers. |
| `Purust.MapIntrinsics.CowMaps`<br>`src/Purust/MapIntrinsics/CowMaps.purs` | Emit | Emits persistent copy-on-write dense Int window and B-tree map data structures. |
| `Purust.MapIntrinsics.CowMapOps`<br>`src/Purust/MapIntrinsics/CowMapOps.purs` | Emit | Emits fast Int, (Int, Int), and polymorphic Map dispatch helpers with AVL interop. |
| `Purust.MapIntrinsics.CowMapMinMax`<br>`src/Purust/MapIntrinsics/CowMapMinMax.purs` | Emit | Emits `findMin`, `findMax`, and delete-min/max helpers for persistent CoW maps. |
| `Purust.MapIntrinsics.CowMapStrOps`<br>`src/Purust/MapIntrinsics/CowMapStrOps.purs` | Emit | Emits specialized string-keyed CoW map lookup, insert, update, and fold helpers with borrowed `&str` probes. |
| `Purust.MapIntrinsics.CowMapStrShared`<br>`src/Purust/MapIntrinsics/CowMapStrShared.purs` | Emit | Emits shared flat string-map insert helpers and owned-key `PursString` map insertion. |
| `Purust.MapIntrinsics.DenseIntWin`<br>`src/Purust/MapIntrinsics/DenseIntWin.purs` | Emit | Emits dense contiguous integer window storage backing compact integer-keyed CoW maps. |
| `Purust.MapIntrinsics.PairIntFlat`<br>`src/Purust/MapIntrinsics/PairIntFlat.purs` | Emit | Emits flat open-addressed `(Int, Int)` hash-table helpers for unboxed composite integer pair keys. |
| `Purust.Opt.MapCowHelpers`<br>`src/Purust/Opt/MapCowHelpers.purs` | Emit | Standard `Map` ADT guards plus inlined `Map.size`, `Map.isEmpty`, and `Map.map` IR matchers. |
| `Purust.MapIntrinsics.FlatMaps`<br>`src/Purust/MapIntrinsics/FlatMaps.purs` | Emit | Emits flat `HashMap` / `HashSet` helpers for read-only integer and string maps. |
| `Purust.MapIntrinsics.LinearMaps`<br>`src/Purust/MapIntrinsics/LinearMaps.purs` | Emit | Emits small linear-scan and borrowed-key helpers for compact integer maps and sets. |
| `Purust.MapIntrinsics.LinearStringMaps`<br>`src/Purust/MapIntrinsics/LinearStringMaps.purs` | Emit | Emits open-addressed inline-key linear string map/set helpers for loop lowering. |
| `Purust.MapIntrinsics.RoStrHashMap`<br>`src/Purust/MapIntrinsics/RoStrHashMap.purs` | Emit | Emits the adaptive read-only string hash map (`__PurustRoStrHashMap`) for loop-invariant lookups. |
| `Purust.MapIntrinsics.ScopedMaps`<br>`src/Purust/MapIntrinsics/ScopedMaps.purs` | Emit | Emits stack-trailed scoped map environment runtime types (`__PurustScopedStrScalarEnv`, `__PurustScopedStrEnv`, `__PurustScopedIntScalarEnv`, `__PurustScopedIntEnv`). |
| `Purust.MapIntrinsics.StrBTree`<br>`src/Purust/MapIntrinsics/StrBTree.purs` | Emit | Emits the compact inline CoW prefix-keyed string B-tree (`StrBTree`) backing persistent `Map String a` operations. |
| `Purust.MapIntrinsics.StrBTreeTail`<br>`src/Purust/MapIntrinsics/StrBTreeTail.purs` | Emit | Emits tail operations (`alter_opt_str`, visitors, `lookup_ref_by`, `map_values_mut`) for `StrBTree`. |
| `Purust.ModuleValues`<br>`src/Purust/ModuleValues.purs` | Runtime | Identifies eligible zero-arity module values and emits thread-local memoization cells. |
| `Purust.NativeArrays`<br>`src/Purust/NativeArrays.purs` | Runtime | Embedded Rust runtime helpers for native `Array` operations. |
| `Purust.RecordFields`<br>`src/Purust/RecordFields.purs` | Runtime | Embedded `RecordFields` and `SharedRecord` runtime backing dynamic records and `Foreign.Object`. |
| `Purust.Runtime`<br>`src/Purust/Runtime.purs` | Runtime | Writes embedded `perceus_ptr` runtime crates, microtask runner, and mtime-preserving files. |
| `Purust.Utf16`<br>`src/Purust/Utf16.purs` | Runtime | UTF-16 code-unit literal encoding and `purust_core` string/char boundary helpers. |
