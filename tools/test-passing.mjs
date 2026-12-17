#!/usr/bin/env node
// Autonomous, zero-purs runner for upstream PureScript compiler passing
// fixtures using purust's embedded `mu` frontend, pre-warmed `.mu-cache`,
// worker-local Cargo target reuse, parallel workers, and deterministic sharding.
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import {
  EXCLUDED_ALL,
  EXCLUDED_RUST_BACKEND,
  invokeBinAsync,
  invokeBinSync,
  partitionFixtures,
  selectFixtures,
  spawnAsync,
  writeRunnerManifest,
} from "./passing-fixtures.mjs";

const rootDir = fileURLToPath(new URL("../", import.meta.url));
const runnerDir = path.join(rootDir, "tests/runner");
const defaultPassingDir = path.resolve(rootDir, "../../purescript/tests/purs/passing");

function parseShard(raw) {
  const m = /^(\d+)\/(\d+)$/.exec(raw ?? "");
  if (!m) throw new Error("--shard must be 0-indexed INDEX/COUNT (for example 0/4)");
  const index = Number(m[1]);
  const total = Number(m[2]);
  if (total < 1 || index < 0 || index >= total) {
    throw new Error(`Invalid shard ${raw} (expected 0 <= index < count)`);
  }
  return { index, total };
}

function parseArgs(argv) {
  const defaultNative = path.join(rootDir, "bin/purust-native");
  const defaultJs = path.join(rootDir, "bin/purust.js");
  const opts = {
    bin: fs.existsSync(defaultNative) ? defaultNative : defaultJs,
    passingDir: defaultPassingDir,
    libRoot: path.resolve(rootDir, ".."),
    dev: false,
    shard: null,
    jobs: Math.max(1, Math.min(4, os.cpus().length)),
    filter: null,
    fixtures: [],
    timeoutMs: 480_000,
    report: null,
    verbose: false,
    probeMu: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--bin") opts.bin = path.resolve(argv[++i]);
    else if (a === "--passing-dir") opts.passingDir = path.resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = path.resolve(argv[++i]);
    else if (a === "--dev") opts.dev = true;
    else if (a === "--release") opts.dev = false;
    else if (a === "--jobs" || a === "-j") opts.jobs = Math.max(1, Number(argv[++i]));
    else if (a === "--timeout-ms") opts.timeoutMs = Math.max(1000, Number(argv[++i]));
    else if (a === "--filter") opts.filter = argv[++i];
    else if (a === "--report") opts.report = path.resolve(argv[++i]);
    else if (a === "--shard") opts.shard = parseShard(argv[++i]);
    else if (a === "--verbose") opts.verbose = true;
    else if (a === "--probe-mu") opts.probeMu = true;
    else if (a === "-h" || a === "--help") {
      console.log(`Usage: node tools/test-passing.mjs [options] [fixture ...]
Options:
  --bin <path>          purust binary (default: bin/purust-native if present, else bin/purust.js)
  --passing-dir <dir>   path to purescript/tests/purs/passing (default: ../../purescript/tests/purs/passing)
  --lib-root <dir>      directory containing purust-* checkouts (default: ..)
  --dev | --release     Cargo build profile (default: --release)
  --shard INDEX/COUNT   run deterministic 0-indexed shard (e.g. 0/4)
  --jobs, -j <n>        parallel worker directories (default: min(4, cpus))
  --filter <substr>     only run fixtures whose name contains substring
  --timeout-ms <ms>     per-step timeout (default: 480000)
  --report <file>       write structured JSON summary report
  --verbose             print each passing fixture`);
      process.exit(0);
    } else if (a.startsWith("-")) {
      throw new Error(`Unknown option: ${a}`);
    } else {
      opts.fixtures.push(a);
    }
  }
  return opts;
}

function warmBase(baseDir, opts) {
  fs.mkdirSync(path.join(baseDir, "src"), { recursive: true });
  fs.writeFileSync(
    path.join(baseDir, "src/Main.purs"),
    "module Main where\nimport Prelude\nimport Effect (Effect)\nimport Effect.Console (log)\nmain :: Effect Unit\nmain = log \"warm\"\n",
  );
  const args = ["--spago", "--main", "Main", "--output", "output", "--ffi-dir", opts.libRoot, "-q"];
  if (opts.dev) args.push("--dev");
  const gen = invokeBinSync(opts.bin, args, { cwd: baseDir, timeout: 180_000 });
  if (gen.status !== 0) {
    throw new Error(`Failed to pre-warm passing workspace:\n${gen.stdout}\n${gen.stderr}`);
  }
  const cargoArgs = ["build", "--manifest-path", "output/purust_output/Cargo.toml"];
  if (!opts.dev) cargoArgs.push("--release");
  const build = spawnSyncOrThrow("cargo", cargoArgs, {
    cwd: baseDir,
    env: { ...process.env, CARGO_INCREMENTAL: "0", RUST_MIN_STACK: process.env.RUST_MIN_STACK || "33554432" },
    timeout: 300_000,
  });
  if (build.status !== 0) {
    throw new Error(`Failed to pre-warm Cargo artifacts:\n${build.stdout}\n${build.stderr}`);
  }
  const baseCacheEntries = new Set(fs.readdirSync(path.join(baseDir, "output/.mu-cache")));
  baseCacheEntries.delete("Main.muc");
  const baseCrateEntries = new Set(fs.readdirSync(path.join(baseDir, "output/purust_output")));
  return { baseCacheEntries, baseCrateEntries };
}

import { spawnSync } from "node:child_process";
function spawnSyncOrThrow(cmd, args, opts) {
  const res = spawnSync(cmd, args, { encoding: "utf8", maxBuffer: 32 * 1024 * 1024, ...opts });
  if (res.error) throw res.error;
  return res;
}

function resetWorkerBetweenFixtures(wDir, baseline) {
  const cacheDir = path.join(wDir, "output/.mu-cache");
  if (fs.existsSync(cacheDir)) {
    for (const entry of fs.readdirSync(cacheDir)) {
      if (!baseline.baseCacheEntries.has(entry)) {
        fs.rmSync(path.join(cacheDir, entry), { recursive: true, force: true });
      }
    }
  }
  const outRoot = path.join(wDir, "output/purust_output");
  if (fs.existsSync(outRoot)) {
    for (const entry of fs.readdirSync(outRoot)) {
      if (entry === "target" || entry === "Cargo.lock") continue;
      if (!baseline.baseCrateEntries.has(entry) || entry === "Purs_Main") {
        fs.rmSync(path.join(outRoot, entry), { recursive: true, force: true });
      }
    }
  }
}

async function runOneFixture(workerDir, file, opts, baseline, cargoTargetDir) {
  const name = path.basename(file);
  const t0 = performance.now();
  resetWorkerBetweenFixtures(workerDir, baseline);

  const srcDir = path.join(workerDir, "src");
  fs.rmSync(srcDir, { recursive: true, force: true });
  fs.mkdirSync(srcDir, { recursive: true });
  fs.copyFileSync(file, path.join(srcDir, "Main.purs"));
  const stem = file.slice(0, -".purs".length);
  for (const ext of [".rs", ".js"]) {
    if (fs.existsSync(stem + ext)) {
      fs.copyFileSync(stem + ext, path.join(srcDir, `Main${ext}`));
    }
  }
  if (fs.existsSync(stem) && fs.statSync(stem).isDirectory()) {
    fs.cpSync(stem, srcDir, { recursive: true });
  }

  const cliArgs = ["--spago", "--main", "Main", "--output", "output", "--ffi-dir", opts.libRoot, "-q"];
  if (opts.dev) cliArgs.push("--dev");

  const comp = await invokeBinAsync(opts.bin, cliArgs, {
    cwd: workerDir,
    timeout: opts.timeoutMs,
  });
  if (comp.error || comp.status !== 0) {
    return {
      ok: false,
      name,
      stage: "compile",
      ms: performance.now() - t0,
      detail: comp.error ? comp.error.message : (comp.stderr || comp.stdout).trim(),
    };
  }

  const env = {
    ...process.env,
    CARGO_TARGET_DIR: cargoTargetDir,
    CARGO_INCREMENTAL: "0",
    RUST_MIN_STACK: process.env.RUST_MIN_STACK || "33554432",
  };
  const cargoArgs = ["build", "--quiet", "--manifest-path", "output/purust_output/Cargo.toml"];
  if (!opts.dev) cargoArgs.push("--release");
  const build = await spawnAsync("cargo", cargoArgs, {
    cwd: workerDir,
    env,
    timeout: opts.timeoutMs,
  });
  if (build.error || build.status !== 0) {
    return {
      ok: false,
      name,
      stage: "cargo-build",
      ms: performance.now() - t0,
      detail: build.error ? build.error.message : (build.stderr || build.stdout).trim(),
    };
  }

  const exe = path.join(cargoTargetDir, opts.dev ? "debug/purust_output" : "release/purust_output");
  const run = await spawnAsync(exe, [], { cwd: workerDir, env, timeout: opts.timeoutMs });
  if (run.error || run.status !== 0) {
    return {
      ok: false,
      name,
      stage: "run",
      ms: performance.now() - t0,
      detail: run.error ? run.error.message : (run.stderr || run.stdout).trim(),
    };
  }
  if (run.stdout.includes("Fail")) {
    return {
      ok: false,
      name,
      stage: "assert",
      ms: performance.now() - t0,
      detail: run.stdout.trim(),
    };
  }
  return { ok: true, name, ms: performance.now() - t0 };
}

function createWorkerDirs(tmpRoot, baseDir, workerCount) {
  const workers = [];
  for (let w = 0; w < workerCount; w += 1) {
    const wDir = path.join(tmpRoot, `w${w}`);
    fs.mkdirSync(wDir, { recursive: true });
    fs.copyFileSync(path.join(baseDir, "spago.yaml"), path.join(wDir, "spago.yaml"));
    if (fs.existsSync(path.join(baseDir, "spago.lock"))) {
      fs.copyFileSync(path.join(baseDir, "spago.lock"), path.join(wDir, "spago.lock"));
    }
    const baseSpago = path.join(baseDir, ".spago");
    if (fs.existsSync(baseSpago)) {
      const target = fs.lstatSync(baseSpago).isSymbolicLink() ? fs.readlinkSync(baseSpago) : baseSpago;
      fs.symlinkSync(target, path.join(wDir, ".spago"));
    }
    fs.cpSync(path.join(baseDir, "output"), path.join(wDir, "output"), {
      recursive: true,
      filter: (p) => path.basename(p) !== "target",
    });
    const cargoTargetDir = path.join(wDir, "cargo-target");
    fs.cpSync(path.join(baseDir, "output/purust_output/target"), cargoTargetDir, { recursive: true });
    workers.push({ wDir, cargoTargetDir });
  }
  return workers;
}

async function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (!fs.existsSync(opts.bin)) throw new Error(`purust binary not found: ${opts.bin}`);
  if (!fs.existsSync(opts.passingDir)) {
    throw new Error(`Passing fixtures directory not found: ${opts.passingDir} (pass --passing-dir or fetch purescript)`);
  }
  const excluded = opts.probeMu ? EXCLUDED_RUST_BACKEND : EXCLUDED_ALL;
  const selected = selectFixtures(opts, opts.passingDir);
  const { active, skipped } = partitionFixtures(selected, excluded);

  const tmpRoot = fs.mkdtempSync(path.join(os.tmpdir(), "purust-passing-"));
  const tStart = performance.now();
  try {
    const baseDir = path.join(tmpRoot, "base");
    fs.mkdirSync(baseDir, { recursive: true });
    writeRunnerManifest(baseDir, opts.libRoot, { rootDir, runnerDir });
    const tWarm0 = performance.now();
    const baseline = warmBase(baseDir, opts);
    const warmMs = Math.round(performance.now() - tWarm0);

    const workerCount = Math.min(opts.jobs, Math.max(1, active.length));
    const workers = createWorkerDirs(tmpRoot, baseDir, workerCount);

    let cursor = 0;
    const results = [];
    const runWorker = async ({ wDir, cargoTargetDir }) => {
      while (cursor < active.length) {
        const idx = cursor++;
        const r = await runOneFixture(wDir, active[idx], opts, baseline, cargoTargetDir);
        results.push(r);
        if (opts.verbose && r.ok) {
          console.log(`  PASS ${r.name} (${Math.round(r.ms)} ms)`);
        } else if (!r.ok) {
          console.error(`  FAIL ${r.name} [${r.stage}] (${Math.round(r.ms)} ms):\n${r.detail.slice(0, 400)}`);
        }
      }
    };
    await Promise.all(workers.map(runWorker));

    const passed = results.filter((r) => r.ok);
    const failed = results.filter((r) => !r.ok);
    const totalSec = ((performance.now() - tStart) / 1000).toFixed(1);
    const slowest = [...results]
      .sort((a, b) => b.ms - a.ms)
      .slice(0, 5)
      .map((r) => `${r.name} (${Math.round(r.ms)}ms)`)
      .join(", ");
    const shardInfo = opts.shard ? ` shard=${opts.shard.index}/${opts.shard.total}` : "";
    const profileInfo = opts.dev ? "dev" : "release";
    console.log(
      `Passing fixtures (${profileInfo}${shardInfo}, warm=${warmMs}ms, total=${totalSec}s): ${passed.length} passed, ${failed.length} failed, ${skipped.length} skipped.`,
    );
    if (slowest) console.log(`Slowest: ${slowest}`);

    if (opts.report) {
      fs.mkdirSync(path.dirname(opts.report), { recursive: true });
      fs.writeFileSync(
        opts.report,
        JSON.stringify(
          {
            schema: 1,
            profile: profileInfo,
            shard: opts.shard,
            totalSelected: selected.length,
            activeCount: active.length,
            passedCount: passed.length,
            failedCount: failed.length,
            skippedCount: skipped.length,
            warmMs,
            totalSeconds: Number(totalSec),
            failed: failed.map((f) => ({ name: f.name, stage: f.stage, detail: f.detail.slice(0, 500) })),
            skipped,
          },
          null,
          2,
        ) + "\n",
      );
    }

    if (failed.length > 0) process.exit(1);
  } finally {
    fs.rmSync(tmpRoot, { recursive: true, force: true });
  }
}

main().catch((err) => {
  console.error(`[test-passing] error: ${err.message}`);
  process.exit(1);
});
