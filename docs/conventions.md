# Codebase conventions

`purust` is organized so contributors can navigate the compiler, tests, and
tooling without wrestling monolithic files. Every rule below is checked
automatically by `npm run check:conventions` (`tools/check-conventions.mjs`)
and `npm run check:docs` (`tools/check-docs.mjs`).

## Directory layout

| Directory | Owns |
| --- | --- |
| `src/Main.purs`, `src/Main/` | CLI entrypoint, pipeline orchestration, and `purust init` scaffolding. |
| `src/Purust/Frontend/` | Embedded `mu` invocation, `.mu-cache`, Spago discovery, and `--watch`. |
| `src/Purust/Host/` | Host integrations (`cargo build`, file watching). |
| `src/Purust/Ffi/` | Idiomatic Rust FFI lexer, parser, and typed bridge generator (exposed via `Purust.IdiomaticFfi`). |
| `src/Purust/CodeGen/` | Acyclic codegen layers: `Types` → `TypeRepr` → `IrCore`/`IrAnalysis`/`IrSimplify` → `*Analysis` → `*Emit` → `Expr/*` → `Bindings`, orchestrated by the thin `Purust.CodeGen` hub. |
| `src/Purust/CodeGen/Prelude/` | Generated `purust_core` crate (`Value`, `FuncN`, record carriers, low-level primitives, FFI runtime). |
| `src/Purust/MapIntrinsics/` | Native AVL, linear, and flat `Data.Map`/`Data.Set` runtime emitters. |
| `src/Purust/*.purs` | Whole-program analyses and semantics-preserving optimization rewrites. |
| `runtime/perceus_ptr/` | Rust pointer & `CellLock` runtime crate (`Rc` and `--features threaded` `Arc`). |
| `tests/` | Unit/codegen tests (`codegen/`), CLI tests (`cli.mjs`), TAST fixtures (`tast/`), and native parity (`native/`). |
| `tools/` | Build, verification, release, and benchmark-guard scripts (no ad-hoc symlinks or scratch files). |
| `docs/` | User guides, internals (`internals/module-map.md`), and release/quality records. |

## Enforced structural rules

1. **Thin `CodeGen` hub**: `src/Purust/CodeGen.purs` stays a thin top-level
   orchestrator (`<= 750` lines) with zero `foreign import` declarations.
   Host-accelerated naming/rendering FFI lives in `src/Purust/CodeGen/TypeRepr.*`.
2. **Acyclic module layering**: specialized emitters (`*Emit.purs`, `Expr/*.purs`)
   receive recursive expression emission through the `EmitExprFn` callback in
   `Purust.CodeGen.Types` rather than importing `Purust.CodeGen`.
3. **Module doc headers**: every module under `src/Main/`, `src/Purust/CodeGen/`,
   `src/Purust/Ffi/`, and `src/Purust/MapIntrinsics/` begins with a `-- | ...`
   one-line responsibility summary.
4. **Module size discipline**: new modules stay `<= 800` lines. Reviewed larger
   modules are tracked explicitly in `tools/conventions-baseline.json` and may
   not grow beyond their recorded ceiling without review.
5. **1:1 module map**: every `src/**/*.purs` file has exactly one row in
   [`docs/internals/module-map.md`](internals/module-map.md).
6. **Clean tests and tools**:
   - Name tests after the compiler pass or language feature they verify — never
     ephemeral iteration numbers (`wave*`).
   - Keep `tools/` free of legacy symlinks and one-off scratch scripts.
7. **General optimizations only**: every performance pass must be a general,
   semantics-preserving transformation validated by generalized regression tests
   and the 3-layer CI guardrail (`tools/ci-benchmark-guard.mjs`). Never hardcode
   benchmark names or narrow single-test pattern matches.
