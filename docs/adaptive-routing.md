# Adaptive Multi-Core CPU and GPU Routing

`purust` automatically routes pure, compute-intensive PureScript operations across three execution tiers from unmodified standard PureScript (`Data.Array`, `Control.Parallel`, pure divide-and-conquer recursion, `Data.Float32`):

1. **Tier 1 (1 CPU core):** small inputs, light kernels, or non-associative/impure code run directly inline with zero thread wakeups, zero GPU init, and zero overhead.
2. **Tier 2 (N CPU cores via `purust_par`):** medium-to-large pure work splits across a lock-free work-stealing thread pool (with dynamic `12x` chunking, Apple Silicon P-core awareness, and safe `Rc` read-only borrowing via `RoSendPtr`).
3. **Tier 3 (GPU via `Purwgsl.Kernel` / `wgpu`):** large, dense pure kernels on `Int`, flat `Record`/ADT words, or opt-in `Float32` execute in WGSL on Metal, Vulkan, or DX12 with lazy VRAM residence (`GpuResidentI32`, `GpuResidentWords`, `GpuResidentF32`), fused adjacent passes, tiled 64x64 matrix multiply, and shared-memory atomic histograms.

If a program has no GPU-eligible kernel (or `--no-gpu` is passed), `purust` emits **zero** `wgpu` dependency in `Cargo.toml` and zero GPU runtime code. If a runtime GPU adapter is absent on the target host, execution falls back silently and bit-exactly to Tier 2 CPU.

## Conservative Purity and Semantics

- **Inter-module purity summaries:** Pure functions are analyzed across module boundaries (recorded in the build cache). Any `Effect`, `ST` mutation escape, `unsafePerformEffect`, throwing partial, or opaque FFI call stays strictly sequential.
- **Associativity & determinism:** Parallel `foldl` and `scanl` only activate on bit-exact associative 32-bit `Int` operators (`+`, `^`, `.&.`, `.|.`, `min`, `max`), preserving identical results across 1c, Nc, and GPU. `Number` (`f64`) folds remain sequential because IEEE-754 addition is non-associative.
- **Honest `Number` (`f64`) handling:** `Number` is never silently demoted to `f32` and never software-emulated where CPU NEON wins.
  - On macOS (Apple Silicon / Metal), `has_shader_f64()` short-circuits at zero cost (`false`), so heavy `Number` maps route to 2-tier multi-core CPU NEON with exact IEEE-754 parity (`NaN`, `-0.0`, `±Inf`).
  - On Vulkan / DX12 adapters exposing `wgpu::Features::SHADER_F64`, native `f64` kernels can dispatch to Tier 3 GPU.
  - For explicit FP32 GPU compute, import `Data.Float32` from `purust-float32` (unboxed `Value::Float32` / `Float32Array`, `GpuResidentF32`, and tiled FP32 MatMul).
- **Bounded unified memory pools:** VRAM storage buffers (`64 MiB` cap) and staging readback buffers (`32 MiB` cap) are pooled and bounded to prevent unbounded GPU memory growth.

## Supported Patterns

- **Data-parallel `Data.Array`:** `map`, `mapWithIndex`, `map f (range lo hi)`, `zipWith`, `foldl` (plus fused `foldl op init (map/zipWith ...)`), `filter`, `mapMaybe`, `scanl`, 2-tier parallel LSD radix `sort` (`Array Int`), flat `Record`/`Tuple`/Sum ADT VRAM arrays, fused adjacent WGSL pipelines (`map >>> map`, `map >>> filter`), VRAM `slice`/`take`/`drop`/`reverse`/`concat`, tiled 64x64 MatMul, and shared-memory histograms (`foldl` + `Array.modifyAt` or `ST.run` + `STArray.modify`).
- **Irregular parallelism & `Control.Parallel`:** N-ary `sequential (f <$> parallel a <*> parallel b ...)`, `parTraverse` / `parSequence` on `Array`, `NonEmptyArray`, `List`, and `Map`, plus automatic fork-join divide-and-conquer recursion (`2` or `4` independent recursive calls, both `Arc` and read-only `Rc`).

## CLI Flags

| Flag | Effect |
| :--- | :--- |
| `--explain-routing` | Print per-site CPU/GPU routing decisions and exact rejection reasons during compilation (zero overhead when omitted). |
| `--no-gpu` | Disable Tier 3 GPU WGSL codegen completely (stay 2-tier CPU, zero `wgpu` dependency). |
| `--no-auto-par` | Disable automatic Tier 2 multi-core CPU routing on pure `Data.Array` and divide-and-conquer operations. |

## Runtime Environment Variables

| Variable | Values | Effect |
| :--- | :--- | :--- |
| `PURUST_ROUTE_TRACE` | `1` / `true` | Emit per-dispatch routing traces to `stderr` (`cpu-par`, `gpu`, `fold-resident`, etc.). |
| `PURUST_NO_GPU` | `1` / `true` | Force runtime fallback from Tier 3 GPU to Tier 2 CPU without touching the GPU adapter. |
| `PURUST_NO_AUTO_PAR` | `1` | Force all auto-parallel CPU operations onto 1 core at runtime. |
| `PURUST_THREADS` | integer `>= 1` | Override the worker thread count used by `purust_par`. |
| `PURUST_PCORES_ONLY` | `1` | Restrict `purust_par` to Apple Silicon performance cores (`hw.perflevel0.physicalcpu`). |
| `PURUST_PAR_STACK_SIZE` | bytes | Override worker thread stack size for deep recursive ASTs. |
| `PURUST_GPU_DISCRETE_HINT` | `1` / `0` | Override discrete vs integrated GPU dispatch threshold heuristic before adapter init. |

## Inspecting Routing Decisions

```bash
purust --explain-routing --build-release
PURUST_ROUTE_TRACE=1 ./dist/app
```
