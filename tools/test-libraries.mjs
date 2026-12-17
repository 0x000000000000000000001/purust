#!/usr/bin/env node
// Autonomous, sharded test runner for sibling `purust-*` library ports.
// Runs each selected library's `./bin/test`, prunes Cargo target/ artifacts
// between libraries to keep disk usage bounded, and optionally verifies git pins
// against bootstrap-sources.json before and after execution.
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { verifyLibraryPins } from "./ci/fetch-bootstrap.mjs";

const rootDir = fileURLToPath(new URL("../", import.meta.url));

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
  const defaultLauncher = path.join(rootDir, "bin/purust");
  const opts = {
    bin: fs.existsSync(defaultNative) ? defaultNative : defaultLauncher,
    libRoot: path.resolve(rootDir, ".."),
    manifest: path.join(rootDir, "bootstrap-sources.json"),
    only: null,
    shard: null,
    verifyPins: false,
    keepGoing: false,
    report: null,
    timeoutMs: 300_000,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--bin") opts.bin = path.resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = path.resolve(argv[++i]);
    else if (a === "--manifest") opts.manifest = path.resolve(argv[++i]);
    else if (a === "--only") opts.only = argv[++i].split(",").map((s) => s.trim()).filter(Boolean);
    else if (a === "--shard") opts.shard = parseShard(argv[++i]);
    else if (a === "--verify-pins") opts.verifyPins = true;
    else if (a === "--keep-going") opts.keepGoing = true;
    else if (a === "--report") opts.report = path.resolve(argv[++i]);
    else if (a === "--timeout-ms") opts.timeoutMs = Math.max(10_000, Number(argv[++i]));
    else if (a === "-h" || a === "--help") opts.help = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  return opts;
}

function pruneCargoTargets(directory) {
  const candidates = [
    path.join(directory, "output/purust_output/target"),
    path.join(directory, "tmp/integration-env/output/purust_output/target"),
  ];
  const fixturesDir = path.join(directory, "test-fixtures");
  if (fs.existsSync(fixturesDir)) {
    for (const entry of fs.readdirSync(fixturesDir, { withFileTypes: true })) {
      if (entry.isDirectory()) {
        candidates.push(path.join(fixturesDir, entry.name, "output/purust_output/target"));
      }
    }
  }
  for (const target of candidates) {
    fs.rmSync(target, { recursive: true, force: true });
  }
}

function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (opts.help) {
    console.log(`Usage: node tools/test-libraries.mjs [options]
Options:
  --bin <path>          purust compiler binary (default: bin/purust-native or bin/purust.js)
  --lib-root <dir>      directory containing purust-* checkouts (default: ..)
  --manifest <path>     bootstrap-sources.json path
  --only a,b,c          comma-separated library names (without purust- prefix)
  --shard INDEX/COUNT   run deterministic 0-indexed shard (e.g. 0/4)
  --verify-pins         verify git revisions match bootstrap-sources.json before & after
  --keep-going          continue past individual library failures
  --report <file>       write structured JSON summary report
  --timeout-ms <ms>     per-library timeout (default: 300000)`);
    return;
  }

  if (!fs.existsSync(opts.bin)) throw new Error(`Compiler binary not found: ${opts.bin}`);
  const manifest = JSON.parse(fs.readFileSync(opts.manifest, "utf8"));
  let names = opts.only ? [...opts.only] : Object.keys(manifest.libraries ?? {}).sort();
  if (opts.shard) {
    names = names.filter((_, idx) => idx % opts.shard.total === opts.shard.index);
  }
  if (names.length === 0) throw new Error("No libraries selected");

  if (opts.verifyPins) {
    verifyLibraryPins(manifest, opts.libRoot, names);
  }

  const results = [];
  const started = performance.now();
  const env = {
    ...process.env,
    PURUST_BIN: opts.bin,
    CARGO_INCREMENTAL: "0",
    RUST_MIN_STACK: process.env.RUST_MIN_STACK || "33554432",
    PATH: `${path.join(rootDir, "node_modules/.bin")}${path.delimiter}${process.env.PATH ?? ""}`,
  };

  function restoreTrackedSpagoLock(dir) {
    const tracked = spawnSync("git", ["-C", dir, "ls-files", "-z", "--", "spago.lock", "*/spago.lock"], {
      encoding: "utf8",
    });
    if (tracked.status === 0 && tracked.stdout) {
      const files = tracked.stdout.split("\0").filter(Boolean);
      if (files.length > 0) {
        spawnSync("git", ["-C", dir, "checkout", "--", ...files], { encoding: "utf8" });
      }
    }
  }

  for (const name of names) {
    const dir = path.join(opts.libRoot, `purust-${name}`);
    const testScript = path.join(dir, "bin/test");
    if (!fs.existsSync(testScript)) {
      results.push({ name, ok: false, ms: 0, detail: `Missing ${testScript}` });
      if (!opts.keepGoing) break;
      continue;
    }
    const t0 = performance.now();
    console.log(`=== Testing purust-${name} ===`);
    const res = spawnSync("./bin/test", [], {
      cwd: dir,
      env,
      encoding: "utf8",
      timeout: opts.timeoutMs,
      maxBuffer: 32 * 1024 * 1024,
    });
    const ms = Math.round(performance.now() - t0);
    pruneCargoTargets(dir);
    restoreTrackedSpagoLock(dir);
    const ok = !res.error && res.status === 0;
    if (ok) {
      console.log(`  [PASS] purust-${name} (${ms} ms)`);
      results.push({ name, ok: true, ms });
    } else {
      const detail = res.error ? res.error.message : `${res.stdout ?? ""}\n${res.stderr ?? ""}`.trim();
      console.error(`  [FAIL] purust-${name} (${ms} ms):\n${detail.slice(-1500)}`);
      results.push({ name, ok: false, ms, detail: detail.slice(-1500) });
      if (!opts.keepGoing) break;
    }
  }

  if (opts.verifyPins) {
    verifyLibraryPins(manifest, opts.libRoot, names);
  }

  const passed = results.filter((r) => r.ok);
  const failed = results.filter((r) => !r.ok);
  const totalSec = ((performance.now() - started) / 1000).toFixed(1);
  console.log(
    `Library suites${opts.shard ? ` (shard ${opts.shard.index}/${opts.shard.total})` : ""}: ${passed.length}/${names.length} passed, ${failed.length} failed (${totalSec}s).`,
  );

  if (opts.report) {
    fs.mkdirSync(path.dirname(opts.report), { recursive: true });
    fs.writeFileSync(
      opts.report,
      JSON.stringify(
        {
          schema: 1,
          shard: opts.shard,
          selected: names,
          passedCount: passed.length,
          failedCount: failed.length,
          totalSeconds: Number(totalSec),
          results,
        },
        null,
        2,
      ) + "\n",
    );
  }

  if (failed.length > 0 || passed.length !== names.length) {
    process.exit(1);
  }
}

main();
