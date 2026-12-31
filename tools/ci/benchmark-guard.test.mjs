import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import {
  canonicalLabel,
  computeMacro40RunnerScale,
  evaluateAbComparison,
  evaluateBuildProfiles,
  evaluateCalibratedGuard,
  geoMean,
  parseBenchmarks,
  resolvePlatformBaseline,
} from "../ci-benchmark-guard.mjs";

const ROOT = fileURLToPath(new URL("../../", import.meta.url));

test("bootstrap-sources.json pins benchmark.polypurs url and 40-char rev", () => {
  const manifest = JSON.parse(fs.readFileSync(path.join(ROOT, "bootstrap-sources.json"), "utf8"));
  assert.match(manifest.benchmark?.polypurs?.url ?? "", /^https:\/\/github\.com\/.+\/polypurs\.git$/);
  assert.match(manifest.benchmark?.polypurs?.rev ?? "", /^[a-f0-9]{40}$/);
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

test("computeMacro40RunnerScale derives median cross-architecture scale from C reference timings", () => {
  const baseline = {
    cases_us: { a: 20, b: 30, c: 40 },
    macro40_ratios_vs_c: { a: 2.0, b: 1.5, c: 1.0 },
  };
  // Derived baseline C timings: a=10us, b=20us, c=40us
  const cMacro40 = { a: { us: 25 }, b: { us: 40 }, c: { us: 72 } };
  // Ratios: [2.5, 2.0, 1.8] -> median = 2.0
  assert.ok(Math.abs(computeMacro40RunnerScale(cMacro40, baseline) - 2.0) < 1e-9);
  assert.equal(computeMacro40RunnerScale(null, baseline), 1.0);
});

test("resolvePlatformBaseline selects matching platform entry or returns null cross-arch", () => {
  const baseline = {
    platform: "darwin-arm64",
    all_total_ms: 4.4,
    platforms: {
      "linux-amd64": { all_total_ms: 14.1, macro40_geomean_vs_c: 1.924 },
      "darwin-arm64": { all_total_ms: 4.4, macro40_geomean_vs_c: 1.38 },
    },
  };
  assert.equal(resolvePlatformBaseline(baseline, "linux-amd64")?.all_total_ms, 14.1);
  assert.equal(resolvePlatformBaseline(baseline, "darwin-arm64")?.all_total_ms, 4.4);
  assert.equal(resolvePlatformBaseline(baseline, "linux-arm64"), null);
});

test("evaluateCalibratedGuard enforces Layer-1 code size (+2% warn / +5% fail) and Layer-2 Pass-1 escalation", () => {
  const mockThresholds = {
    code_size_warn_ratio: 1.02,
    code_size_fail_ratio: 1.05,
    code_size_min_delta_bytes: 1024,
    runtime_warn_ratio: 1.05,
    runtime_fail_ratio: 1.1,
    runtime_min_delta_ms: 0.25,
    compile_warn_ratio: 1.05,
    compile_fail_ratio: 1.15,
    compile_min_delta_ms: 150,
    ab_escalation_trigger_ratio: 1.05,
    ab_fail_ratio: 1.05,
  };
  const mockEvaluate = ({ name, kind, currentValue, baselineValue, rawDelta, thresholds }) => {
    const ratio = currentValue / baselineValue;
    const delta = rawDelta ?? currentValue - baselineValue;
    if (kind === "code_size") {
      if (ratio > thresholds.code_size_fail_ratio && delta > thresholds.code_size_min_delta_bytes) {
        return { name, kind, status: "fail", ratio, needsAb: false, reason: `${name} fail` };
      }
      if (ratio > thresholds.code_size_warn_ratio && delta > thresholds.code_size_min_delta_bytes) {
        return { name, kind, status: "warn", ratio, needsAb: false, reason: `${name} warn` };
      }
      return { name, kind, status: "pass", ratio, needsAb: false, reason: "ok" };
    }
    const warnR = thresholds[`${kind}_warn_ratio`];
    const failR = thresholds[`${kind}_fail_ratio`];
    const minD = thresholds[`${kind}_min_delta_ms`];
    if (ratio >= failR && delta >= minD) {
      return { name, kind, status: "fail", ratio, needsAb: true, reason: `${name} fail` };
    }
    if (ratio >= warnR && delta >= minD) {
      return { name, kind, status: "warn", ratio, needsAb: true, reason: `${name} warn` };
    }
    return { name, kind, status: "pass", ratio, needsAb: false, reason: "ok" };
  };

  const baseline = {
    code_size: { totalBytes: 10000000, maxFileBytes: 2000000 },
    all_total_ms: 10.0,
  };
  const platformBaseline = {
    compiler_host: "native",
    compile_release_ms: 5000,
    compile_release_norm: 100,
    compile_warm_ms: 5000,
    compile_warm_norm: 100,
    all_total_ms: 10.0,
    runtime_norm: 0.25,
    macro40_geomean_vs_c: 1.9,
  };

  // Clean pass: no warnings, no failures, no ABBA escalation
  const clean = evaluateCalibratedGuard({
    evaluateMetric: mockEvaluate,
    thresholds: mockThresholds,
    codeSize: { totalBytes: 10050000, maxFileBytes: 2010000, maxFile: "purust_core/src/lib.rs" },
    baseline,
    platformBaseline,
    currentHost: "native",
    relCompileMs: 5100,
    relCompileNorm: 102,
    warmCompileMs: 5050,
    warmCompileNorm: 101,
    allTotalMs: 10.2,
    runtimeNorm: 0.255,
    macro40GeomeanVsC: 1.92,
    macro40TotalMs: 6.0,
  });
  assert.equal(clean.failures.length, 0);
  assert.equal(clean.warnings.length, 0);
  assert.equal(clean.runtimeNeedsAb, false);
  assert.equal(clean.compileNeedsAb, false);

  // Code size +6% fails deterministically; runtime +8% triggers Pass 2 ABBA escalation
  const alerted = evaluateCalibratedGuard({
    evaluateMetric: mockEvaluate,
    thresholds: mockThresholds,
    codeSize: { totalBytes: 10600000, maxFileBytes: 2060000, maxFile: "purust_core/src/lib.rs" },
    baseline,
    platformBaseline,
    currentHost: "native",
    relCompileMs: 5800,
    relCompileNorm: 116,
    warmCompileMs: 5000,
    warmCompileNorm: 100,
    allTotalMs: 10.8,
    runtimeNorm: 0.27,
    macro40GeomeanVsC: 2.05,
    macro40TotalMs: 6.0,
  });
  assert.equal(alerted.failures.length, 1);
  assert.equal(alerted.warnings.length, 1);
  assert.equal(alerted.runtimeNeedsAb, true);
  assert.equal(alerted.compileNeedsAb, true);
});

test("evaluateBuildProfiles catches prepare_ms explosions and fast_path regressions", () => {
  const clean = evaluateBuildProfiles({
    currentHost: "native",
    relProf: { status: "completed", prepare_ms: 1200 },
    warmProf: { status: "completed", fast_path: true, cache_misses: 0, prepare_ms: 150 },
    incProf: { status: "completed", fast_path: true, cache_misses: 1, prepare_ms: 180 },
  });
  assert.deepEqual(clean, []);

  const regressed = evaluateBuildProfiles({
    currentHost: "native",
    relProf: { status: "completed", prepare_ms: 18000 },
    warmProf: { status: "completed", fast_path: false, cache_misses: 2, prepare_ms: 6500 },
    incProf: { status: "completed", fast_path: false, cache_misses: 5, prepare_ms: 13000 },
  });
  assert.equal(regressed.length, 7);
  assert.match(regressed.join("\n"), /cold Release prepare_ms/);
  assert.match(regressed.join("\n"), /warm no-op expected fast_path === true/);
  assert.match(regressed.join("\n"), /1-file incremental literal edit expected fast_path === true/);

  // JS host has no native cache; still enforces cold Release prepare_ms ceiling and valid warm/inc JSON.
  const jsClean = evaluateBuildProfiles({
    currentHost: "js",
    relProf: { status: "completed", prepare_ms: 2000 },
    warmProf: { status: "completed", fast_path: false, cache_misses: 300, prepare_ms: 2000 },
    incProf: { status: "completed", fast_path: false, cache_misses: 300, prepare_ms: 2000 },
  });
  assert.deepEqual(jsClean, []);
});
