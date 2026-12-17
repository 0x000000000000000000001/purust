#!/usr/bin/env node
// Quality identity, option parsing, and shard report merger for
// tools/release/release-quality.mjs (modeled on gopurs/tools/release/release-quality-report.mjs).
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { arch, platform } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const sha256 = (file) => createHash("sha256").update(readFileSync(file)).digest("hex");

export function currentTarget() {
  return `${platform()}-${{ x64: "amd64", arm64: "arm64" }[arch()] ?? arch()}`;
}

export function qualityIdentity(root) {
  const git = (...args) => execFileSync("git", args, { cwd: root, encoding: "utf8" }).trim();
  const cmd = (prog, args) => execFileSync(prog, args, { cwd: root, encoding: "utf8" }).trim();
  const jsPath = join(root, "bin/purust.js");
  const nativePath = join(root, "bin/purust-native");
  return {
    source: {
      commit: git("rev-parse", "HEAD"),
      dirty: Boolean(git("status", "--porcelain", "--untracked-files=all", "--", ":!bin/purust.js")),
    },
    target: process.env.PURUST_RELEASE_TARGET || currentTarget(),
    github: process.env.GITHUB_ACTIONS === "true"
      ? {
          repository: process.env.GITHUB_REPOSITORY ?? null,
          runId: process.env.GITHUB_RUN_ID ?? null,
          runAttempt: process.env.GITHUB_RUN_ATTEMPT ?? null,
        }
      : null,
    compiler: {
      javascriptSha256: existsSync(jsPath) ? sha256(jsPath) : null,
      nativeSha256: existsSync(nativePath) ? sha256(nativePath) : null,
    },
    tools: {
      node: process.version,
      rustc: cmd("rustc", ["--version"]),
      cargo: cmd("cargo", ["--version"]),
    },
  };
}

export function combineQualityReports({ core, fixtures = [], libraries = [], build = null }) {
  assert.equal(core?.schema, 1, "Core quality report must have schema 1");
  assert.equal(core.status, "passed", "Core quality report did not pass");
  assert.equal(core.phase, "core", "Expected core phase report");
  assert.equal(core.requestedFull, true, "Core report must be from a --full run");

  const expectedShards = (items, label) => {
    assert.equal(items.length, 4, `Expected 4 ${label} shard reports, got ${items.length}`);
    const seen = new Set();
    for (const item of items) {
      assert.equal(item.schema, 1);
      assert.equal(item.status, "passed", `${label} shard ${item.shard?.index} did not pass`);
      assert.equal(item.phase, label);
      assert.equal(item.shard?.count, 4);
      assert.ok(Number.isInteger(item.shard?.index) && item.shard.index >= 0 && item.shard.index < 4);
      assert.ok(!seen.has(item.shard.index), `Duplicate ${label} shard ${item.shard.index}`);
      seen.add(item.shard.index);
      assert.deepEqual(item.identity.source, core.identity.source, `${label} shard source identity differs from core`);
      assert.equal(item.identity.target, core.identity.target, `${label} shard target differs from core`);
      assert.equal(
        item.identity.compiler.nativeSha256,
        core.identity.compiler.nativeSha256,
        `${label} shard native compiler hash differs from core`,
      );
    }
    return [...items].sort((a, b) => a.shard.index - b.shard.index);
  };

  const sortedFixtures = expectedShards(fixtures, "fixtures");
  const sortedLibraries = expectedShards(libraries, "libraries");

  if (build) {
    assert.equal(build.schema, 1);
    assert.equal(build.target, core.identity.target, "Build metadata target differs from core quality");
    assert.equal(build.source.commit, core.identity.source.commit, "Build metadata commit differs from core quality");
    const nativeArtifact = build.artifacts?.find((a) => a.name === `purust-${build.version}-${build.target}`);
    assert.ok(nativeArtifact, "Build metadata missing native binary artifact");
    assert.equal(
      nativeArtifact.sha256,
      core.identity.compiler.nativeSha256,
      "Native binary SHA-256 differs between build metadata and quality report",
    );
  }

  const allPhases = [core, ...sortedFixtures, ...sortedLibraries];
  const mergedGates = [];
  let idx = 1;
  for (const rep of allPhases) {
    for (const gate of rep.gates ?? []) {
      assert.equal(gate.passed, true, `Gate ${gate.name} did not pass`);
      mergedGates.push({ ...gate, index: idx++ });
    }
  }

  return {
    schema: 1,
    requestedFull: true,
    full: true,
    phase: "all",
    shard: null,
    identity: core.identity,
    status: "passed",
    phases: allPhases.map((rep) => ({
      phase: rep.phase,
      shard: rep.shard,
      gates: rep.gates.length,
      identity: rep.identity,
    })),
    gates: mergedGates,
  };
}

function main(argv) {
  const opts = { core: null, fixtures: [], libraries: [], build: null, out: null };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--core") opts.core = resolve(argv[++i]);
    else if (a === "--fixtures") opts.fixtures.push(resolve(argv[++i]));
    else if (a === "--libraries") opts.libraries.push(resolve(argv[++i]));
    else if (a === "--build") opts.build = resolve(argv[++i]);
    else if (a === "--out") opts.out = resolve(argv[++i]);
    else if (a === "-h" || a === "--help") {
      console.log(
        "Usage: node tools/release/release-quality-report.mjs --core FILE --fixtures FILE... --libraries FILE... [--build FILE] --out FILE",
      );
      return;
    } else {
      throw new Error(`Unknown option: ${a}`);
    }
  }
  assert.ok(opts.core && opts.out, "--core and --out are required");
  const readJson = (p) => JSON.parse(readFileSync(p, "utf8"));
  const merged = combineQualityReports({
    core: readJson(opts.core),
    fixtures: opts.fixtures.map(readJson),
    libraries: opts.libraries.map(readJson),
    build: opts.build ? readJson(opts.build) : null,
  });
  mkdirSync(dirname(opts.out), { recursive: true });
  writeFileSync(opts.out, JSON.stringify(merged, null, 2) + "\n");
  console.log(`Merged ${merged.phases.length} quality phase reports (${merged.gates.length} gates) -> ${opts.out}`);
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main(process.argv.slice(2));
}
