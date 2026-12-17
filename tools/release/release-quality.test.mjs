import assert from "node:assert/strict";
import { test } from "node:test";
import { combineQualityReports } from "./release-quality-report.mjs";

const identity = {
  source: { commit: "a".repeat(40), dirty: false },
  target: "linux-amd64",
  github: { repository: "0x000000000000000000001/purust", runId: "100", runAttempt: "1" },
  compiler: { javascriptSha256: "b".repeat(64), nativeSha256: "c".repeat(64) },
  tools: { node: "v24.8.0", rustc: "rustc 1.96.0", cargo: "cargo 1.96.0" },
};

const mkShard = (phase, index) => ({
  schema: 1,
  requestedFull: true,
  full: false,
  phase,
  shard: { index, count: 4 },
  identity,
  status: "passed",
  gates: [{ index: 1, name: `${phase}-${index}`, passed: true }],
});

test("combineQualityReports merges core + 4 fixture shards + 4 library shards and verifies build metadata", () => {
  const core = {
    schema: 1,
    requestedFull: true,
    full: false,
    phase: "core",
    shard: null,
    identity,
    status: "passed",
    gates: [{ index: 1, name: "codegen-suite", passed: true }],
  };
  const fixtures = [0, 1, 2, 3].map((i) => mkShard("fixtures", i));
  const libraries = [0, 1, 2, 3].map((i) => mkShard("libraries", i));
  const build = {
    schema: 1,
    version: "1.0.0",
    target: "linux-amd64",
    source: { commit: "a".repeat(40), tag: "v1.0.0", dirty: false },
    artifacts: [{ name: "purust-1.0.0-linux-amd64", sha256: "c".repeat(64) }],
  };

  const merged = combineQualityReports({ core, fixtures, libraries, build });
  assert.equal(merged.full, true);
  assert.equal(merged.phase, "all");
  assert.equal(merged.phases.length, 9);
  assert.equal(merged.gates.length, 9);

  // Missing shard fails
  assert.throws(
    () => combineQualityReports({ core, fixtures: fixtures.slice(0, 3), libraries, build }),
    /Expected 4 fixtures shard reports/,
  );

  // Mismatched binary hash fails
  assert.throws(
    () =>
      combineQualityReports({
        core,
        fixtures,
        libraries,
        build: { ...build, artifacts: [{ name: "purust-1.0.0-linux-amd64", sha256: "d".repeat(64) }] },
      }),
    /Native binary SHA-256 differs/,
  );
});
