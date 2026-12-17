#!/usr/bin/env node
// Comprehensive, JSON-evidenced release quality campaign runner modeled on
// gopurs/tools/release/release-quality.mjs.
//
// Modes:
//   Default (quick CI):
//     conventions, docs, charts, checksums, package, embed, launcher, install,
//     ci-tools, runtime (Rc+Arc), all codegen tests, CLI (JS+native),
//     JS-vs-native output identity, representative passing fixtures, and
//     representative core purust-* libraries.
//   --full --phase core:
//     all non-sharded quality gates (with --require-examples on identity).
//   --full --phase fixtures --shard I --shard-count 4:
//     shard I/4 of all active upstream PureScript passing fixtures (dev + release).
//   --full --phase libraries --shard I --shard-count 4:
//     shard I/4 of all 57 pinned purust-* library suites (with git pin verification).
//   --full (no --phase):
//     runs core + all active fixtures + all 57 libraries sequentially.
import { spawnSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";
import { QUICK_LIBRARIES, QUICK_PASSING_FIXTURES } from "../ci/gates.mjs";
import { qualityIdentity } from "./release-quality-report.mjs";

const root = fileURLToPath(new URL("../../", import.meta.url));

function parseArgs(argv) {
  const opts = {
    full: false,
    phase: "all",
    shard: null,
    shardCount: null,
    report: null,
    libRoot: resolve(root, ".."),
    passingDir: resolve(root, "../../purescript/tests/purs/passing"),
    skipFixtures: false,
    skipLibraries: false,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--full") opts.full = true;
    else if (a === "--phase") opts.phase = argv[++i];
    else if (a === "--shard") opts.shard = Number.parseInt(argv[++i], 10);
    else if (a === "--shard-count") opts.shardCount = Number.parseInt(argv[++i], 10);
    else if (a === "--report") opts.report = resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = resolve(argv[++i]);
    else if (a === "--passing-dir") opts.passingDir = resolve(argv[++i]);
    else if (a === "--skip-fixtures") opts.skipFixtures = true;
    else if (a === "--skip-libraries") opts.skipLibraries = true;
    else if (a === "-h" || a === "--help") opts.help = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  if (!["all", "core", "fixtures", "libraries"].includes(opts.phase)) {
    throw new Error(`Invalid --phase: ${opts.phase}`);
  }
  if (opts.shard !== null || opts.shardCount !== null) {
    if (!Number.isInteger(opts.shard) || !Number.isInteger(opts.shardCount) || opts.shard < 0 || opts.shard >= opts.shardCount) {
      throw new Error(`Invalid shard options: --shard ${opts.shard} --shard-count ${opts.shardCount}`);
    }
  }
  return opts;
}

function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (opts.help) {
    console.log(
      "Usage: node tools/release/release-quality.mjs [--full [--phase core|fixtures|libraries] [--shard I --shard-count N]] [--lib-root DIR] [--passing-dir DIR] [--report DIR]",
    );
    return;
  }

  const nativeBin = join(root, "bin/purust-native");
  if (!existsSync(nativeBin)) {
    throw new Error("Build bin/purust-native before running release quality gates");
  }

  const identity = qualityIdentity(root);
  const reportDir = opts.report ?? mkdtempSync(join(tmpdir(), "purust-quality-"));
  mkdirSync(reportDir, { recursive: true });
  const reportFile = join(reportDir, "quality.json");
  if (existsSync(reportFile)) throw new Error(`Quality report already exists: ${reportFile}`);

  const shardObj = opts.shard !== null ? { index: opts.shard, count: opts.shardCount } : null;
  const gates = [];
  let status = "running";
  let failure = null;

  const save = () => {
    writeFileSync(
      reportFile,
      JSON.stringify(
        {
          schema: 1,
          requestedFull: opts.full,
          full: opts.full && opts.phase === "all",
          phase: opts.phase,
          shard: shardObj,
          identity,
          status,
          error: failure,
          gates,
        },
        null,
        2,
      ) + "\n",
    );
  };

  const runGate = (name, cmd, args, extraEnv = {}, timeout = 600_000) => {
    const index = gates.length + 1;
    const log = join(reportDir, `${String(index).padStart(3, "0")}-${name.replace(/[^A-Za-z0-9_-]+/g, "-")}.log`);
    console.log(`[release-quality] (${index}) ${name}`);
    const t0 = performance.now();
    const res = spawnSync(cmd, args, {
      cwd: root,
      env: { ...process.env, CARGO_INCREMENTAL: "0", ...extraEnv },
      encoding: "utf8",
      maxBuffer: 64 * 1024 * 1024,
      timeout,
    });
    const combined = `${res.stdout ?? ""}${res.stderr ?? ""}`;
    writeFileSync(log, combined, "utf8");
    const passed = !res.error && res.status === 0;
    const gate = {
      index,
      name,
      command: [cmd, ...args],
      log,
      exitCode: res.status,
      signal: res.signal,
      milliseconds: Math.round(performance.now() - t0),
      passed,
      ...(passed ? {} : { error: res.error ? res.error.message : `Exited with ${res.status}` }),
    };
    gates.push(gate);
    save();
    if (!passed) {
      process.stderr.write(combined.slice(-6000));
      throw new Error(`Gate '${name}' failed (${gate.error}); see ${log}`);
    }
    console.log(`  [PASS] ${name} (${gate.milliseconds} ms)`);
  };

  save();
  try {
    if (opts.phase === "all" || opts.phase === "core") {
      runGate("conventions", process.execPath, ["tools/check-conventions.mjs"]);
      runGate("docs-sync", process.execPath, ["tools/sync-docs.mjs", "--check"]);
      runGate("docs-links-and-map", process.execPath, ["tools/check-docs.mjs"]);
      runGate("readme-charts", process.execPath, ["tools/gen-readme-charts.mjs", "--check"]);
      runGate("bootstrap-checksums", process.execPath, ["tools/bootstrap-checksums.mjs", "--require-all"]);
      runGate("npm-package-surface", process.execPath, ["tools/check-package.mjs"]);
      runGate("embedded-runtime", process.execPath, ["--test", "tests/embed-runtime.mjs"]);
      runGate("launcher-contract", process.execPath, ["--test", "tests/launcher.mjs"]);
      runGate("install-script", process.execPath, ["--test", "tests/install-script.mjs"]);
      runGate("ci-and-release-tools", process.execPath, [
        "--test",
        "tools/ci/benchmark-guard.test.mjs",
        "tools/ci/policy.test.mjs",
        "tools/ci/gates.test.mjs",
        "tools/ci/release-draft.test.mjs",
        "tools/ci/select-artifact.test.mjs",
        "tools/checks/check-output-identity.test.mjs",
        "tools/release/release-prepare.test.mjs",
        "tools/release/release-quality.test.mjs",
      ]);
      runGate("runtime-perceus-ptr-local", "cargo", ["test", "--manifest-path", "runtime/perceus_ptr/Cargo.toml"]);
      runGate("runtime-perceus-ptr-threaded", "cargo", [
        "test",
        "--manifest-path",
        "runtime/perceus_ptr/Cargo.toml",
        "--features",
        "threaded",
      ]);
      runGate("codegen-suite", "npm", ["run", "test:codegen"], {}, 1_200_000);
      runGate("cli-js-and-native", process.execPath, ["--test", "tests/cli.mjs"]);
      runGate("host-output-identity", process.execPath, [
        "tools/checks/check-output-identity.mjs",
        "--lib-root",
        opts.libRoot,
        ...(existsSync(join(opts.libRoot, "purust-prelude")) ? ["--require-examples"] : []),
      ]);
    }

    if (opts.phase === "fixtures" || (opts.phase === "all" && opts.full && !opts.skipFixtures)) {
      const shardArgs = shardObj ? ["--shard", `${shardObj.index}/${shardObj.count}`] : [];
      runGate(
        `passing-fixtures-dev${shardObj ? `-shard-${shardObj.index}` : ""}`,
        process.execPath,
        [
          "tools/test-passing.mjs",
          "--bin",
          nativeBin,
          "--passing-dir",
          opts.passingDir,
          "--lib-root",
          opts.libRoot,
          "--dev",
          "--jobs",
          "2",
          ...shardArgs,
          "--report",
          join(reportDir, `passing-dev${shardObj ? `-s${shardObj.index}` : ""}.json`),
        ],
        {},
        3_600_000,
      );
      runGate(
        `passing-fixtures-release${shardObj ? `-shard-${shardObj.index}` : ""}`,
        process.execPath,
        [
          "tools/test-passing.mjs",
          "--bin",
          nativeBin,
          "--passing-dir",
          opts.passingDir,
          "--lib-root",
          opts.libRoot,
          "--release",
          "--jobs",
          "2",
          ...shardArgs,
          "--report",
          join(reportDir, `passing-release${shardObj ? `-s${shardObj.index}` : ""}.json`),
        ],
        {},
        3_600_000,
      );
    } else if (!opts.full && opts.phase === "all" && !opts.skipFixtures && existsSync(opts.passingDir)) {
      runGate(
        "passing-fixtures-quick",
        process.execPath,
        [
          "tools/test-passing.mjs",
          "--bin",
          nativeBin,
          "--passing-dir",
          opts.passingDir,
          "--lib-root",
          opts.libRoot,
          "--dev",
          "--jobs",
          "2",
          "--report",
          join(reportDir, "passing-quick.json"),
          ...QUICK_PASSING_FIXTURES,
        ],
        {},
        600_000,
      );
    }

    if (opts.phase === "libraries" || (opts.phase === "all" && opts.full && !opts.skipLibraries)) {
      const shardArgs = shardObj ? ["--shard", `${shardObj.index}/${shardObj.count}`] : [];
      runGate(
        `libraries${shardObj ? `-shard-${shardObj.index}` : ""}`,
        process.execPath,
        [
          "tools/test-libraries.mjs",
          "--bin",
          nativeBin,
          "--lib-root",
          opts.libRoot,
          "--verify-pins",
          ...shardArgs,
          "--report",
          join(reportDir, `libraries${shardObj ? `-s${shardObj.index}` : ""}.json`),
        ],
        {},
        3_600_000,
      );
    } else if (!opts.full && opts.phase === "all" && !opts.skipLibraries && existsSync(join(opts.libRoot, "purust-prelude"))) {
      runGate(
        "libraries-quick",
        process.execPath,
        [
          "tools/test-libraries.mjs",
          "--bin",
          nativeBin,
          "--lib-root",
          opts.libRoot,
          "--only",
          QUICK_LIBRARIES.join(","),
          "--report",
          join(reportDir, "libraries-quick.json"),
        ],
        {},
        1_200_000,
      );
    }

    if (!isDeepStrictEqual(qualityIdentity(root), identity)) {
      throw new Error("Source or compiler identity changed during release quality gates");
    }

    status = "passed";
    save();
    console.log(
      `PASS: release-quality (${opts.full ? `full/${opts.phase}` : "quick"}): ${gates.length} gate(s) passed. Report: ${reportFile}`,
    );
  } catch (err) {
    status = "failed";
    failure = err.message;
    save();
    console.error(`[release-quality] FAILED: ${err.message}`);
    console.error(`Retained logs and report: ${reportDir}`);
    process.exitCode = 1;
  }
}

main();
