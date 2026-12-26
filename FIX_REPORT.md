# `purust` Fix Report (`blitz-fix/purust`)

Worktree: `/Users/0x1/Documents/htdocs/blitz-24h/fix-purust`
Branch: `blitz-fix/purust` (based on `6381fb9`)

## Summary of Fixes Committed

1. **`e85ed0b` (`runtime/perceus_ptr/` safety + `f58aa60` submodule import fix):** Reconciled all 14 Miri/Loom safety, UB, leak, deadlock, and race fixes from `blitz-24h/purust-miri` into `runtime/perceus_ptr/` (plus `runtime/perceus_ptr/loom_tests/`), fixed `use self::sync::...` in `threaded.rs` so `perceus_ptr` compiles both as a standalone crate and as an embedded `mod perceus_ptr`, and refreshed `src/Purust/Runtime.go` via `node tools/embed-native-runtime.mjs`.
2. **`09c3f95` (P0 codegen bugs `E0382`, `E0599`, `E0425`, `E0600` + `Ord Number` `NaN` parity):**
   - **P0 `E0382` use-after-move of `Value::into_*` (`RC-R1`, `purs-deflate` Bug 1, `purs-symfony-routing` §2):** Fixed `PrimOp2`, `PrimOp1`, `TypedArm`, `Branch`, `LetOptBranch`, `AppBorrowArgs`, `Helpers` so non-last uses (and borrowed/guarded positions) of `Value`-typed locals borrow via `.unwrap_*()` / `.clone()` instead of consuming `self` twice via `.into_*()`. General across `Int`, `Number`, `Boolean`, `Char`, `String`, `Record`, `ADT`, `newtype`.
   - **P0 `E0599` release-only Arena ADT + `StringInto` (`RC-R2`):** Prevented `StringInto` (`__into`) from emitting `.as_ref()` on `&'__a Node__Arena<'__a>` when `activeArena` is active, and aligned arena enum matching with the arena reference type.
   - **P0 `E0425` `--release` string-builder (`__into`) pass (`purs-symfony-yaml` §1.4):** Fixed `src/Purust/Opt/StringInto.purs` so local recursive `LetRec` bindings that remain referenced in value position (not exclusively via `__into` sink calls) are preserved instead of deleted.
   - **P0 `E0600` unary minus precedence in bitwise ops (`RC-R3`):** Parenthesized operands in bitwise/negate casts (`(((-256) as i32) as u32)`) so Rust `as` does not bind tighter than unary `-`.
   - **`Ord Number` `NaN` compiler-side parity (`RC-R6`):** Fixed `FusedOptEmit.purs` and `AppPreludeEmit.purs` so inlined `Data_Ord_ordNumberImpl` (3-arg, 5-arg, and local-dict paths) evaluates `if a < b { LT } else if a == b { EQ } else { GT }`, matching official PureScript JS semantics (`compare x NaN == GT`, `compare NaN NaN == GT`, `compare (-0.0) 0.0 == EQ`).
3. **`6fc4487` (Perf cliff: spurious `--threaded` auto-activation on synchronous `Node.FS.Sync` / `Node.Process` CLIs):**
   - **Root cause:** Purely synchronous CLIs (`purs-csv`, `purs-deflate`, `purs-symfony-routing`, `purs-symfony-yaml`) import `Node.Process` (calling only `argv`, `exit'`, `setExitCode`), which contains a type-only `import Node.Stream (Readable, Writable)` and whose `Node.Process.rs` FFI defines unused `Purs_Node_Stream::*` / `thread::spawn` / `OnceLock<Rc<...>>` items alongside sync exports. Whole-module / whole-package detection treated the entire program as needing `--threaded` (`Arc` + atomic `CellLock`).
   - **General fix:** Added `src/Purust/Threading/Reachability.purs` to compute value-level binding and FFI-item reachability from `mainModule.main` (ignoring type-only imports), updated `src/Purust/Threading.js` and `src/Purust/Threading.purs` with a comment/string-aware top-level Rust item splitter and per-export FFI threading/crate closure analysis plus cache-invariant single-threaded FFI pruning (`pruneFfiForSingleThreaded`), and updated `src/Purust/Workspace.purs` to prune unreachable crates in both grouped and ungrouped workspaces. Real concurrent/stream programs (`Effect.Aff`, `Control.Parallel` + `Aff`, `Effect.AVar`, `Node.Stream`, `Node.FS.Async`, `Node.Process.stdin`/`process`) continue to auto-enable `--threaded`.
4. **`5c784d6` (Perf cliff: `Data.Array.ST.Partial.peek`/`poke` lowering + scalar `STRef` `Boolean`/`Number`/`Char` scalarization):**
   - Added unified `extractPartialPeekCall`, `extractPartialPokeCall`, `effectResultType` (`Purust.CodeGen.Ir.AltJoin`), and `matchScalarRefRead` (`Purust.CodeGen.Ir.KeyOrd`).
   - Fixed `ST h a` 2-argument result type extraction (`ADT "ST" _ [h, a]` and `TypeApp`) across `Ownership.purs`, `Effects.purs`, `STWorkerAnalysis.purs`, and `STWorkerHelpers.purs` (previously matched only 1-arg `Effect a`, which caused `STRef Int` locals written from another `STRef.read` or `ST.Partial.peek` to lose `i64` scalarization).
   - Generalized local `STRef` scalarization to `Boolean` (`bool`), `Number` (`f64`), and `Char` (`char`) alongside `Int` (`i64`), plus direct unboxed `bool` conditions (`while __purust_lref_flag { ... }` and multi-step `targetUnboxedEffScalar = Just Boolean`) in `ST.while` / `ST.until`.
   - Lowered `Data.Array.ST.Partial.peekImpl`/`pokeImpl` and `peek`/`poke` to direct `Vec<T>` indexing on local unboxed `STArray`s, hoisted slice BCE (`__cl_st_`) in counted `ST.for` loops, unboxed `&[T]`/`&mut Vec<T>` STWorker specializations (including workers containing `ST.while`/`ST.for` and `STRef`s), and direct `Data_Array_ST_Partial_peek_ref_now`/`poke_ref_now` borrowing fallbacks (preserving exact OOB/negative panic messages and aliasing fallbacks).
5. **`3a514f4` (Apply-ready sibling FFI patches under `patches/`):** Verified empirically in `/tmp` copies against the official `/opt/homebrew/bin/purs` JS oracle and verified with `git apply --check` on fresh copies (no sibling repos outside this worktree were modified):
   - `patches/purust-integers.patch`: `Data_Int_quot` / `Data_Int_rem` handle divisor `0` (`0`, no panic, fixes `RC-R4`/`RC-R5`) and wrap `i32::MIN / -1` -> `i32::MIN` and `i32::MIN % -1` -> `0` via `wrapping_div`/`wrapping_rem` (fixes `RC-R8`).
   - `patches/purust-numbers.patch`: `Data_Number_min`/`max` propagate `NaN` and preserve `+/-0.0` (`RC-R7`), `Data_Number_sign` preserves `NaN`, `+0.0`, and `-0.0` (`RC-R9`), `Data_Number_pow` returns `NaN` for `exp.is_nan()` or `(|base| == 1 && exp.is_infinite())` (`RC-G3`), and `Data_Number_round` implements bit-exact ECMAScript `Math.round` (ties toward `+Inf`, `[-0.5, -0.0]` -> `-0.0`, exact Sterbenz difference avoiding double-rounding near `0.5` and `>= 2^52`, fixes `RC-G4` `Int.round (-1.5) == -1`).
   - `patches/purust-prelude.patch`: `Data_Ord_ordNumberImpl` uses `if a < b { lt } else if a == b { eq } else { gt }` (`RC-R6`).
   - `patches/purust-node-process.patch`: `Node_Process_exit`/`exitImpl` only emit `"exit"` when `PROCESS.get()` is already initialized instead of constructing an `EventEmitter` on exit. (`Node.Process.setExitCode` was also verified empirically to work already via `purust_core::microtasks::set_exit_code` and `finish_process()`, exiting with status `2` in single-threaded `Rc` mode.)
6. **`d362ab2` (Bundle rebuild):** Rebuilt worktree `bin/purust.js` cleanly via `spago bundle --module Main --platform node --outfile bin/purust.js --bundle-type app --minify`.

## Before / After Repro Matrix & Generated-Code Inspection

| Issue / Repro | Before | After (`blitz-fix/purust`) | Generated Code / Verification |
| --- | --- | --- | --- |
| `RC-R1` (`compile-error-6706ebc0`, `x + x` on `Value`) | `rustc E0382`: double `.into_int()` move | `-2147483648` (matches JS oracle) | Left operand borrows `.unwrap_int()`, last use moves `.into_int()` (zero clone) |
| `purs-deflate` Bug 1 (multi-use `STRef.read`) | `rustc E0382`: double `.into_int()` move | `8` (matches JS oracle) | `ST h Int` unboxed directly to `Copy` `i64`; even boxed `Value` borrows non-last uses |
| `purs-symfony-routing` §2 (fused `array_get_opt` literal guard) | `rustc E0382` in `--release` | `SELFTEST passed=363/363`, `PARITY EXACT` | Guard borrows `&__opt` before match body consumes it |
| `RC-R2` (`compile-error-cd4af455`, Arena ADT + `StringInto`) | `rustc E0599` in `--release` (`.as_ref()` on `&'__a Node__Arena`) | `L(20,0.25,true,leaf)` (matches JS oracle) | Direct `match purs_local_0 { crate::C2_Node__Arena::... }` |
| `purs-symfony-yaml` §1.4 (`StringInto` local `LetRec`) | `rustc E0425` in `--release` | `534/534` unit + `124/124` oracle, `EXACT PARITY` | Value-referenced `LetRec` preserved alongside `__into` sink |
| `RC-R3` (`compile-error-b9635ca6`, `Bits.zshr (-256) s`) | `rustc E0600` (`-256 as u32`) | `true` (matches JS oracle) | `((((-256) as i32) as u32).wrapping_shr(...))` |
| `--threaded` cliff on `purs-csv` / `Node.FS.Sync` + `Node.Process` | `[purust] auto-enabled --threaded (Node.Stream detected)` | Single-threaded `Rc` (`Purs_Node_Stream` pruned, `477/477` selftest + `10k` stress `EXACT PARITY`) | Value-level reachability ignores type-only `Node.Stream` import; real `Effect.Aff`/`Node.Stream`/`Node.Process.process` still auto-enable `--threaded` |
| `Data.Array.ST.Partial.peek`/`poke` + `STRef` `Boolean`/`Number`/`Char` | `call_func2`/`call_func3` closure dispatch + boxed `STRef` in `ST.while` | `StPartialRepro`: `7:1.5:1.5:'Z'` (matches JS oracle) | Specialized `findChain__st<'__st>(&'__st [i32], ...)`, `TlsScratchVec<i32>`, `__cl_st_` BCE in `ST.for`, `Vec<f64>`, `bool`/`f64`/`char`/`i64` stack `STRef`s, unboxed `while` condition |
| `RC-R4..RC-R9`, `RC-G3`, `RC-G4` (via `patches/*.patch`) | Panic on `/ 0`, `2147483648` overflow, `EQ` on `NaN`, swallowed `NaN` in `min`/`max`, `-1.0` for `sign (-0.0)`, `1.0` for `pow 1 NaN`, `-2` for `Int.round (-1.5)` | Bit-exact parity with JS oracle in both `--release` and `--dev` (`diff` empty; `rem x 0 == 0` safe without panic) | Verified in `/tmp` workspace pointing `spago.yaml` at patched sibling copies; all 4 patches pass `git apply --check` on fresh copies |
| `Node.Process.setExitCode 2` | Already wired via `purust_core::microtasks` | Exits with code `2` in single-threaded `Rc` mode | Verified end-to-end with `ExitCodeRepro` |
| `runtime/perceus_ptr/` 14 Miri/Loom bugs | Unreconciled UB/leak/deadlock/race bugs | 50/50 `cargo test`, 50/50 Miri strict-provenance, 50/50 Miri Tree Borrows, 17/17 Loom | Embedded into `src/Purust/Runtime.go` and verified via `npm run test:embed` |

## Test Suites Executed

All commands were run inside `/Users/0x1/Documents/htdocs/blitz-24h/fix-purust` with `CARGO_BUILD_JOBS=2 GOMAXPROCS=2 RAYON_NUM_THREADS=2`:

- `npm run check:conventions`: PASSED (341 PureScript modules checked, CodeGen hub=744 lines).
- `npm run test:embed`: PASSED.
- `npm run test:runtime`: PASSED (26/26 local + 24/24 threaded = 50/50 tests).
- Miri & Loom (after `e85ed0b`): 50/50 Miri (`-Zmiri-strict-provenance`), 50/50 Miri Tree Borrows (`-Zmiri-tree-borrows -Zmiri-strict-provenance`), 17/17 Loom (`runtime/perceus_ptr/loom_tests`).
- `npm run test:package`: PASSED (30 files, package surface OK).
- `npm run test:cli`: PASSED (5/5 tests).
- New and updated permanent codegen regression suites (all pass in both `Rc` and `Arc` modes):
  - `tests/codegen/p0-ownership-arena-stringinto-bitwise.mjs` (3/3 passed)
  - `tests/codegen/threading-autodetect.mjs` (8/8 passed)
  - `tests/codegen/st-partial-and-scalar-stref.mjs` (3/3 passed: structural + Rc + Arc multi-type, IEEE-754 `NaN`/`-0.0`/`+/-Inf`/non-associativity, aliasing, escaping fallback, OOB/negative `catch_unwind` panics)
  - `tests/codegen/purs-string-and-local-ref-passes.mjs` (3/3 passed)
  - `tests/codegen/local-prelude-dict-and-nested-borrow.mjs` (3/3 passed, updated `NaN` `Ord` expectation from legacy `99` to JS-spec `1` / `GT`)
  - `tests/codegen/auto-par-fork-join.mjs` (3/3 passed, verified `self::sync` embedded submodule fix)
- Full `npm run test:codegen`: 306/306 runnable tests passed (16 sibling-path tests such as `effect-ffi.mjs`, `json-ffi.mjs`, `primitive-modulo.mjs` skipped/ENOENT solely because `/Users/0x1/Documents/htdocs/blitz-24h/` only symlinks `purust-st`, `purust-unsafe-coerce`, and `purust-assert`, not the remaining `../purust-*` sibling packages; zero codegen or runtime failures).
- Real rewrite end-to-end verification in `/tmp` using this worktree's `bin/purust.js` (`--release`):
  - `purs-symfony-routing`: compiles cleanly in `--release`, single-threaded `Rc`, `SELFTEST passed=363/363 failed=0 digest=433398141`, `PARITY EXACT vs purs.parity.out`.
  - `purs-symfony-yaml`: compiles cleanly in `--release` (`Main` + `Test.Main`), single-threaded `Rc`, `534/534` unit suite, `124/124` oracle differential suite, `LARGE ROUNDTRIP` / `BENCH` / `ORACLE` all exact parity.
  - `purs-csv`: compiles cleanly in `--release`, single-threaded `Rc` (`--threaded` NOT enabled, `perceus_ptr` `threaded` feature NOT enabled, `Purs_Node_Stream` pruned), `SELFTEST OK: 477/477 passed digest=38e38c75`, `STREAM-STRESS OK: bytes=681796 chunk=4096 rows=10000 fields=60000 digest=5f1c9106`, `--help` exit code `2`, exact parity vs official `purs` JS.

## Remaining Items & Merge Notes

- **Applying sibling FFI patches:** Apply the 4 unified diffs in `patches/` directly to their respective sibling repositories:
  - `git -C ../purust-integers apply <purust>/patches/purust-integers.patch`
  - `git -C ../purust-numbers apply <purust>/patches/purust-numbers.patch`
  - `git -C ../purust-prelude apply <purust>/patches/purust-prelude.patch`
  - `git -C ../purust-node-process apply <purust>/patches/purust-node-process.patch`
- **Other `purs-diff-fuzz` entries intentionally out of scope for `purust`:**
  - `compile-error-38345376` (`Record.merge` polymorphic row constraint): shared `mu` frontend bug across all 5 `mu`-based backends.
  - `output-mismatch-2726245d` (`Bits.zshr (-87) 0`) and `output-mismatch-32f4726b` (`Int.toNumber (Int.rem (-230) (-230))`): JS-only numeric leaks (`4294967209` outside signed 32-bit `Int`, `-0.0` in `Int`); all native backends intentionally preserve signed 32-bit `Int`.
- **Merge note:** Branch `blitz-fix/purust` is clean, self-contained, and ready to merge or cherry-pick onto `main` after reviewing the 7 commits (`e85ed0b` through `d362ab2` plus this report). After merging into the main checkout where all `../purust-*` siblings are present, run `npm run test:codegen` to also exercise the 16 sibling-FFI codegen tests.
