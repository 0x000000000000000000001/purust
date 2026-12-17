import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import {
  canonicalLabel,
  evaluateAbComparison,
  geoMean,
  parseBenchmarks,
} from "../ci-benchmark-guard.mjs";

const ROOT = fileURLToPath(new URL("../../", import.meta.url));

test("bootstrap-sources.json pins benchmark.altbak url and 40-char rev", () => {
  const manifest = JSON.parse(fs.readFileSync(path.join(ROOT, "bootstrap-sources.json"), "utf8"));
  assert.match(manifest.benchmark?.altbak?.url ?? "", /^https:\/\/github\.com\/.+\/altbak\.pub\.git$/);
  assert.match(manifest.benchmark?.altbak?.rev ?? "", /^[a-f0-9]{40}$/);
});

test("canonicalLabel normalizes trailing mode tags and colons", () => {
  assert.equal(canonicalLabel("RBTree (10k):"), "RBTree");
  assert.equal(canonicalLabel("NumNBody50:"), "NumNBody50");
  assert.equal(canonicalLabel("ArrayMap10000"), "ArrayMap10000");
});

test("parseBenchmarks extracts benchmark labels and microsecond timings", () => {
  const sample = `
(Test)
  ArrayMap10000 (pure):
(Output & Warm-up)
  123456
(Execution time - best of 10)
  42.5 μs
(Test)
  RBTree:
(Output & Warm-up)
  999
(Execution time - best of 10)
  120.25 μs
`;
  assert.deepEqual(parseBenchmarks(sample), [
    { label: "ArrayMap10000", us: 42.5 },
    { label: "RBTree", us: 120.25 },
  ]);
});

test("geoMean and evaluateAbComparison detect regressions without false positives", () => {
  assert.ok(Math.abs(geoMean([1, 4]) - 2) < 1e-9);

  const ok = evaluateAbComparison(
    { a: 1000, b: 2000 },
    { a: 1050, b: 1980 },
  );
  assert.equal(ok.failures.length, 0);
  assert.equal(ok.casesCompared, 2);
  assert.ok(ok.geomeanRatio < 1.05);

  const regressed = evaluateAbComparison(
    { a: 2000, b: 2000 },
    { a: 4500, b: 2000 },
  );
  assert.ok(regressed.failures.length >= 2);
  assert.match(regressed.failures.join("\n"), /same-runner A\/B/);
});
