# Codebase conventions

`purust` is organized so contributors can navigate the compiler, tests, and
tooling without wrestling monolithic files. Every rule below is checked
automatically by `npm run check:conventions` (`tools/check-conventions.mjs`)
and `npm run check:docs` (`tools/check-docs.mjs`).

## Directory layout

| Directory | Owns |
| --- | --- |
| `src/Main.purs`, `src/Main/` | CLI entrypoint, option parsing (`Options`), pipeline orchestration, and `purust init` scaffolding (`Init`). |
| `src/Purust/Frontend/` | Embedded `mu` invocation, `.mu-cache`, Spago discovery, `--watch`, and host I/O adapters. |
| `src/Purust/Host/` | Host integrations (`cargo build`, file watching). |
| `src/Purust/Ffi/` | Idiomatic Rust FFI lexer, parser, type mapper, and typed bridge generator (exposed via `Purust.IdiomaticFfi`). |
| `src/Purust/Analysis/` | Whole-program metadata, local naming, class fields, record layouts, and Perceus reuse/borrow analyses. |
| `src/Purust/Opt/` | Semantics-preserving optimization rewrites (ADT monomorphization, balanced-tree slab loops, catamorphism/list/function/thunk/generic fusion, closure defunctionalization, scalarization, unboxed loop states). |
| `src/Purust/CodeGen/` | Acyclic codegen subsystems: `Types`, `TypeRepr/*`, `Ir/*`, `Array/*`, `List/*`, `Map/*`, `Effect/*`, `Loop/*`, `Expr/*`, `Bindings/*`, orchestrated by the thin `Purust.CodeGen` hub. |
| `src/Purust/CodeGen/Prelude/` | Generated `purust_core` crate (`Value`, `FuncN`, record carriers, stack strings, low-level primitives, FFI runtime). |
| `src/Purust/ListIntrinsics/` | Native `Data.List` intrinsic matching, TCO producer/consumer analysis, and Rust runtime helpers. |
| `src/Purust/MapIntrinsics/` | Native AVL, CoW B-tree, dense-Int, linear, and flat `Data.Map`/`Data.Set` runtime emitters. |
| `runtime/perceus_ptr/` | Rust pointer and `CellLock` runtime crate (`Rc` and `--features threaded` `Arc`). |
| `tests/` | Unit/codegen tests (`codegen/`), CLI tests (`cli.mjs`), TAST fixtures (`tast/`), and native parity (`native/`). |
| `tools/` | Build, verification, release, and benchmark-guard scripts (no ad-hoc symlinks or scratch files). |
| `docs/` | User guides, internals (`internals/module-map.md`), and release/quality records. |

## Enforced structural rules

1. **Thin `CodeGen` hub**: `src/Purust/CodeGen.purs` stays a thin top-level
   orchestrator (`<= 750` lines) with zero `foreign import` declarations.
   Host-accelerated naming/rendering FFI lives in `src/Purust/CodeGen/TypeRepr.*`.
2. **Acyclic module layering**: specialized emitters (`Array/*`, `List/*`,
   `Map/*`, `Effect/*`, `Expr/*`, `Bindings/*`) receive recursive expression
   emission through the `EmitExprFn` callback in `Purust.CodeGen.Types` rather
   than importing `Purust.CodeGen`.
3. **Module doc headers**: every PureScript module under `src/` begins with a
   `-- | ...` responsibility summary.
4. **Module size discipline**: every PureScript module under `src/` stays
   `<= 800` lines (`tools/conventions-baseline.json` keeps zero exceptions).
5. **1:1 module map**: every `src/**/*.purs` file has exactly one row in
   [`docs/internals/module-map.md`](internals/module-map.md).
6. **Clean tests and tools**:
   - Name tests after the compiler pass or language feature they verify, never
     ephemeral iteration numbers (`wave*`).
   - Keep `tools/` free of legacy symlinks and one-off scratch scripts.
7. **Standard punctuation**: source files, tools, and active documentation
   avoid em-dashes (`U+2014`) in favor of standard punctuation.
8. **General optimizations only**: every performance pass must be a general,
   semantics-preserving transformation validated by generalized regression tests
   and the 3-layer CI guardrail (`tools/ci-benchmark-guard.mjs`). Never hardcode
   benchmark names or narrow single-test pattern matches.
