# Architecture overview

`purust` is an ahead-of-time PureScript-to-Rust compiler built on a typed
abstract syntax tree (`tcorefn` / TAST) pipeline. Unlike standard PureScript
CoreFn (which erases types at call sites), `purust` retains structural types,
ADT memory layouts, type-class dictionaries, row layouts, and polymorphic
instantiations all the way into Rust code generation.

## Pipeline

```text
  .purs sources (Spago / --sources)
        │
        ▼
  1. Frontend (embedded mu, or --from-corefn typed purs fork)
        │  Preserves ann.type, dataDecls, classDecls, ForAll,
        │  ConstrainedType, Row/Record tails, TypeApp
        ▼
  2. Prepare & Metadata (Purust.Analysis.*, Purust.DataLayout)
        │  Global function arities, class struct fields, value-enum detection,
        │  uniform-scalar record layouts, --main reachability pruning
        ▼
  3. Optimize (purescript-backend-optimizer + Purust.Opt.* rewrite passes)
        │  Inlining, beta/case reduction, AdtMonomorph, BalancedLoop,
        │  CatamorphismFusion, ClosureDefunc, DecoderSchemas, ListFusion,
        │  FunctionFusion, ThunkFusion, RecordScalarization, UnboxedRecState
        ▼
  4. Code Generation (Purust.CodeGen + Purust.CodeGen.*)
        │  Unboxed primitives (i64, f64, bool, char, String), native enums/structs,
        │  tail-call loops, Perceus in-place ADT reuse, child-slot updates,
        │  field permutations, record update stealing, UTF-16 literals
        ▼
  5. Threading, Cargo Deps & Workspace Emission (Purust.Threading, Purust.Cargo.*, Purust.Workspace, Purust.Runtime)
        │  Automatic Rc vs Arc / Tokio detection and rewrite, root Cargo.toml
        │  parsing, FFI crate scanning + built-in stdlib catalog, Cargo.lock
        │  sync, embedded purust_core and perceus_ptr crates, per-module or
        │  grouped Cargo crates with [workspace.dependencies], idiomatic Rust
        │  FFI bridges, mtime-preserving writes
        ▼
  6. Native Executable (Purust.Host.Cargo, optional -o / --build)
        │  cargo build [--release] + atomic binary install
        ▼
  Standalone zero-GC native binary
```

## Key design choices

- **TAST-first unboxing**: Monomorphic functions compile directly to Rust `pub fn`
  signatures taking and returning unboxed `i64`, `f64`, `bool`, `char`, `String`,
  value enums (`#[derive(Clone, Copy)]`), or typed `Rc<Enum>` / `Rc<ClassStruct>`
  instead of dynamic `Value` thunks.
- **Zero-GC memory management & Perceus reuse**: Pure synchronous programs
  compile with `std::rc::Rc` and `perceus_ptr::PerceusPtr` using compile-time
  liveness tracking (`alive` sets), unique-owner field moves (`Rc::get_mut`),
  in-place constructor reuse (`__purust_rebuild_*`), and structural child-slot
  updates. Whenever `Effect.Aff`, `Effect.AVar`, async Node I/O, or async/threaded
  Rust FFI is reachable from `--main`, `purust` automatically switches to
  multi-threaded `Arc` and enables Tokio (with `--threaded` / `--single-threaded`
  available as explicit overrides).
- **Exact PureScript semantics**:
  - 32-bit signed `Int` arithmetic and bitwise operations (including IEEE-754
    `(a * b) | 0` multiplication via `purust_core::int_mul`).
  - Lossless UTF-16 `String` and `Char` code-unit semantics including unpaired
    surrogates ([String representation](string-representation.md)).
  - Exact JS key enumeration order on `RecordFields` / `SharedRecord`, with lazy
    hash indexing for large `Foreign.Object` maps.
- **Zero-config stdlib & single root `Cargo.toml`**: Official `purust-*`
  libraries need no `Cargo.toml` (`Purust.Cargo.Deps` ships built-in defaults
  for their crates). Projects with third-party Rust FFI crates declare them in
  one standard root `Cargo.toml` (or `--cargo-toml <path>`); `purust` scans
  `.rs` files for external crate references, wires `[workspace.dependencies]`
  and `{ workspace = true }` per crate, rebases relative `path`/`[patch.*]`
  entries, syncs sibling `Cargo.lock`, and fails fast on missing crates.
- **Multi-host architecture**: All compiler logic lives in PureScript under
  `src/` with thin `.rs`, `.js`, and `.go` host FFI shims, allowing byte-for-byte
  identical Rust code generation across the self-hosted native Rust binary
  (`bin/purust-native`), the Node.js host (`bin/purust.js`), and the optional
  Go host fallback (`npm run build:native:go`).

See the [module map](internals/module-map.md) for a 1:1 responsibility index of
every module in `src/`.
