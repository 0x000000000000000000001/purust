#!/usr/bin/env node
// Two-layer CI benchmark and compile-time guardrail powered by polypurs and its
// shared universal calibrator (polypurs/bin/ci/calibrator.mjs).
//
// Layer 1 (deterministic, zero timing noise, blocking):
//   - Zero-purs compilation of polypurs full benchmark suite (AppWip) in cold Release,
//     warm incremental no-op (mtime preservation), and optional --dev
//   - --profile-build JSON integrity: status === "completed", >= 200 emitted modules,
//     0 rewrite-limit warnings
//   - Emitted Rust code-size budget: +2% warn / +5% fail (min delta 1024 B)
//   - General structural codegen sentinels on hot emitted modules
//   - 100% exact oracle validation across all suite benchmarks via polypurs/bin/benchmark/validate.py
//
// Layer 2 Pass 1 (universal C11 probe interleaved before & after each phase):
//   - Interleaves ~50ms C11 cpu_alu + mem_alloc probe around cold Release compile,
//     warm incremental compile, --dev compile, and AppWip runtime execution
//   - Absolute compile-time ceilings (blocking)
//   - Normalized ratios (same-platform baseline): +5% warn, +10% runtime fail
//     (macro40 G(purust/C) and normalized total), +15% compile fail
//
// Layer 2 Pass 2 (conditional paired interleaved ABBA escalation):
//   - With --base-compiler and --ab-on-alert, triggered ONLY when Pass 1 crosses
//     alert (>= +5%), alternating A-B, B-A, ... on the same runner with a strict
//     +5% blocking gate (zero overhead when Pass 1 is green)
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const BASELINE_PATH = path.join(ROOT, "tools/ci-benchmark-baseline.json");

const LIBRARY_DEPS = [
  "foldable-traversable",
  "refs",
  "enums",
  "tailrec",
  "exceptions",
  "foreign-object",
  "functions",
  "integers",
  "lazy",
  "lists",
  "numbers",
  "ordered-collections",
  "record",
  "tuples",
  "unfoldable",
  "transformers",
  "identity",
  "newtype",
  "nonempty",
  "control",
];

const parseArgs = (argv) => {
  const defaultNative = path.join(ROOT, "bin/purust-native");
  const defaultJs = path.join(ROOT, "bin/purust.js");
  const defaultPolypurs = fs.existsSync(path.resolve(ROOT, "../../polypurs-purust"))
    ? path.resolve(ROOT, "../../polypurs-purust")
    : path.resolve(ROOT, "../../polypurs");
  const opts = {
    bin: fs.existsSync(defaultNative) ? defaultNative : defaultJs,
    baseCompiler: null,
    abOnAlert: false,
    polypurs: defaultPolypurs,
    clonePolypurs: null,
    libRoot: path.resolve(ROOT, ".."),
    summaryFile: process.env.GITHUB_STEP_SUMMARY || null,
    jsonOut: null,
    writeBaseline: false,
    skipDevRun: false,
    warnOnly: false,
    maxCompileReleaseMs: 60000,
    maxCompileWarmMs: 25000,
    maxCompileDevMs: 45000,
    maxPrepareReleaseMs: 15000,
    maxPrepareWarmMs: 5000,
    maxSingleModuleMs: 15000,
    maxCargoBuildMs: 360000,
    codeSizeWarnRatio: 1.02,
    codeSizeTotalMultiplier: 1.05,
    codeSizeMaxFileMultiplier: 1.05,
    macroGeomeanMultiplier: 1.5,
    macroCaseMultiplier: 3.5,
    macroCaseMinCUs: 20,
    macroCaseMinDeltaUs: 2000,
    totalMultiplier: 3.0,
    caseMultiplier: 5.0,
    caseMinBaselineUs: 150,
    caseMinDeltaUs: 2500,
    abGeomeanFailRatio: 1.05,
    abTotalFailRatio: 1.05,
    abCaseFailRatio: 1.75,
    abCaseMinBaseUs: 150,
    abCaseMinDeltaUs: 1500,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--bin" || a === "--compiler") opts.bin = path.resolve(argv[++i]);
    else if (a === "--base-compiler") opts.baseCompiler = argv[++i] ? path.resolve(argv[i]) : null;
    else if (a === "--ab-on-alert") opts.abOnAlert = true;
    else if (a === "--polypurs") opts.polypurs = path.resolve(argv[++i]);
    else if (a === "--clone-polypurs") opts.clonePolypurs = path.resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = path.resolve(argv[++i]);
    else if (a === "--summary-file" || a === "--markdown") opts.summaryFile = path.resolve(argv[++i]);
    else if (a === "--json" || a === "--report") opts.jsonOut = path.resolve(argv[++i]);
    else if (a === "--write-baseline") opts.writeBaseline = true;
    else if (a === "--skip-dev-run") opts.skipDevRun = true;
    else if (a === "--warn-only") opts.warnOnly = true;
    else if (a === "-h" || a === "--help") {
      console.log(
        "Usage: node tools/ci-benchmark-guard.mjs [--compiler|--bin <purust>] [--base-compiler <purust>] [--ab-on-alert] [--polypurs <dir> | --clone-polypurs <dir>] [--lib-root <dir>] [--markdown|--summary-file <md>] [--report|--json <file>] [--write-baseline] [--skip-dev-run] [--warn-only]",
      );
      process.exit(0);
    } else {
      throw new Error(`Unknown option: ${a}`);
    }
  }
  return opts;
};

const runCmd = (cmd, args, opts = {}) => {
  const t0 = performance.now();
  const res = spawnSync(cmd, args, { encoding: "utf8", maxBuffer: 64 * 1024 * 1024, ...opts });
  return { ...res, wallMs: performance.now() - t0 };
};

const invokePurust = (bin, args, cwd, timeout = 180000) =>
  bin.endsWith(".js")
    ? runCmd(process.execPath, ["--stack-size=65536", bin, ...args], { cwd, timeout })
    : runCmd(bin, args, { cwd, timeout });

const loadUniversalCalibrator = async (polypursDir) => {
  const calPath = path.join(polypursDir, "bin/ci/calibrator.mjs");
  if (!fs.existsSync(calPath)) {
    throw new Error(`Missing universal calibrator in polypurs checkout: ${calPath}`);
  }
  const mod = await import(pathToFileURL(calPath).href);
  const { runUniversalProbe, measureInterleaved, runPairedAB, evaluateMetric, DEFAULT_THRESHOLDS } = mod;
  if (!runUniversalProbe || !measureInterleaved || !runPairedAB || !evaluateMetric || !DEFAULT_THRESHOLDS) {
    throw new Error(`Incomplete calibrator exports in ${calPath}`);
  }
  return { runUniversalProbe, measureInterleaved, runPairedAB, evaluateMetric, DEFAULT_THRESHOLDS };
};

const calibrateRustRunner = (workDir) => {
  const srcPath = path.join(workDir, "rust_cal.rs");
  const binPath = path.join(workDir, "rust_cal");
  fs.writeFileSync(
    srcPath,
    `use std::hint::black_box;
use std::time::Instant;
fn kernel(n: i64) -> i64 {
    let mut s: i64 = 0;
    let mut i: i64 = 0;
    while i < n {
        s = (s.wrapping_add((i.wrapping_mul(31)) ^ (i >> 3))) & 0x3fff_ffff;
        i += 1;
    }
    s
}
fn main() {
    let n = black_box(20_000_000i64);
    let _ = black_box(kernel(n));
    let mut best_ms = f64::INFINITY;
    let mut chk = 0i64;
    for _ in 0..7 {
        let t0 = Instant::now();
        chk = black_box(kernel(n));
        let ms = t0.elapsed().as_secs_f64() * 1000.0;
        if ms < best_ms { best_ms = ms; }
    }
    println!("{{\\"cal_ms\\": {:.4}, \\"checksum\\": {}}}", best_ms, chk);
}
`,
    "utf8",
  );
  const comp = runCmd("rustc", ["-O", "--edition=2021", srcPath, "-o", binPath], { timeout: 60000 });
  if (comp.status !== 0) throw new Error(`rustc calibration failed:\n${comp.stderr}`);
  const run = runCmd(binPath, [], { timeout: 30000 });
  if (run.status !== 0) throw new Error(`rust calibration run failed:\n${run.stderr}`);
  return JSON.parse(run.stdout.trim());
};

const runMacro40CReference = (polypursDir, workDir) => {
  const cSrc = path.join(polypursDir, "bin/benchmark/c-reference/macro40.c");
  if (!fs.existsSync(cSrc)) return null;
  const cc = process.env.CC || "cc";
  const binPath = path.join(workDir, "macro40_c");
  const comp = runCmd(cc, ["-O3", "-std=gnu11", cSrc, "-o", binPath, "-lm"], { timeout: 60000 });
  if (comp.status !== 0) {
    throw new Error(`C reference macro40.c compile failed (${cc}):\n${comp.stderr}`);
  }
  const run = runCmd(binPath, [], { timeout: 120000 });
  if (run.status !== 0) {
    throw new Error(`C reference macro40 run failed:\n${run.stderr}`);
  }
  return JSON.parse(run.stdout);
};

const prepareWorkspace = (polypursDir, libRoot) => {
  const isUnified = fs.existsSync(path.join(polypursDir, "bin/benchmark/cases.json"));
  const hasLegacyAppAll = fs.existsSync(path.join(polypursDir, "src/AppAll.purs"));
  if (!isUnified && !hasLegacyAppAll) {
    throw new Error(`Invalid --polypurs checkout (missing bin/benchmark/cases.json and src/AppAll.purs): ${polypursDir}`);
  }
  const entryModule = isUnified ? "AppWip" : "AppAll";
  const work = fs.mkdtempSync(path.join(os.tmpdir(), "purust-bench-guard-"));
  const srcOut = path.join(work, "src");
  fs.cpSync(path.join(polypursDir, "src"), srcOut, {
    recursive: true,
    filter: (p) => {
      const base = path.basename(p);
      return !(
        base === "scaling" ||
        base === "extended" ||
        base === "JsonTypedAst" ||
        base.startsWith("JsonTypedAst.") ||
        base === "JsonDecoding" ||
        base.startsWith("JsonDecoding.")
      );
    },
  });

  let expectedCount = 143;
  if (isUnified) {
    const genScript = `
import pathlib, sys
sys.path.insert(0, ${JSON.stringify(path.join(polypursDir, "bin/benchmark"))})
from status_suite import generate_suite_module, suite_plan
plan = suite_plan("rust", include_wip=True, mode="pure")
pathlib.Path(${JSON.stringify(path.join(srcOut, "AppWip.purs"))}).write_text(
    generate_suite_module(plan["cases"], module_name="AppWip", mode="pure")
)
print(len(plan["cases"]))
`;
    const genRes = runCmd("python3", ["-B", "-c", genScript], { cwd: polypursDir, timeout: 30000 });
    if (genRes.status !== 0) {
      throw new Error(`Failed to generate AppWip.purs:\n${genRes.stderr || genRes.stdout}`);
    }
    const parsedCount = Number(genRes.stdout.trim().split(/\s+/).pop());
    if (Number.isInteger(parsedCount) && parsedCount > 0) {
      expectedCount = parsedCount;
    }
  }

  const yamlTemplate = fs.readFileSync(path.join(polypursDir, "run/bak/rust/spago.rust.yaml"), "utf8");
  let yaml = yamlTemplate.replace(/^(\s*path:\s*)"([^"\n]+)"/gm, (_m, prefix, rel) => {
    const base = path.basename(rel);
    if (base.startsWith("purust-")) {
      return `${prefix}${JSON.stringify(path.join(libRoot, base))}`;
    }
    return `${prefix}${JSON.stringify(path.resolve(polypursDir, rel))}`;
  });

  const depMatch = yaml.match(/^  dependencies:\n((?:    - [^\n]+\n)*)/m);
  if (!depMatch) throw new Error("Cannot locate dependencies block in spago.rust.yaml");
  const existing = new Set([...depMatch[1].matchAll(/^    - ([^\n]+)$/gm)].map((m) => m[1]));
  const additions = LIBRARY_DEPS.filter((d) => !existing.has(d))
    .map((d) => `    - ${d}\n`)
    .join("");
  yaml =
    yaml.slice(0, depMatch.index + depMatch[0].length) +
    additions +
    yaml.slice(depMatch.index + depMatch[0].length);
  fs.writeFileSync(path.join(work, "spago.yaml"), yaml, "utf8");

  // Reuse cached .spago + spago.lock from polypurs locally when available; otherwise run `spago fetch`.
  const cachedDir = ["pure-wip-included", "pure-stable"]
    .map((name) => path.join(polypursDir, "run/bak/rust/modes", name))
    .find((dir) => fs.existsSync(path.join(dir, ".spago")) && fs.existsSync(path.join(dir, "spago.lock")));
  if (cachedDir) {
    fs.symlinkSync(path.join(cachedDir, ".spago"), path.join(work, ".spago"));
    fs.copyFileSync(path.join(cachedDir, "spago.lock"), path.join(work, "spago.lock"));
  } else {
    const spagoBin = fs.existsSync(path.join(ROOT, "node_modules/.bin/spago"))
      ? path.join(ROOT, "node_modules/.bin/spago")
      : "spago";
    const shimDir = path.join(work, ".purs-version-shim");
    fs.mkdirSync(shimDir, { recursive: true });
    fs.writeFileSync(path.join(shimDir, "purs"), "#!/bin/sh\necho 0.15.17\n", { mode: 0o755 });
    const fetched = runCmd(spagoBin, ["fetch"], {
      cwd: work,
      timeout: 180000,
      env: { ...process.env, PATH: `${shimDir}${path.delimiter}${process.env.PATH || ""}` },
    });
    fs.rmSync(shimDir, { recursive: true, force: true });
    if (fetched.status !== 0) {
      throw new Error(`spago fetch failed:\n${fetched.stderr || fetched.stdout}`);
    }
  }
  return { work, entryModule, isUnified, expectedCount };
};

const parseCompileOutput = (raw) => {
  const profMatch = raw.match(/^\[purust\] build-profile: (\{.+\})$/m);
  const totalMatch = raw.match(/^\[purust\] backend total: (\d+) ms$/m);
  const rewriteWarnings = (raw.match(/rewrite limit/gi) || []).length;
  return {
    profile: profMatch ? JSON.parse(profMatch[1]) : null,
    backendTotalMs: totalMatch ? Number(totalMatch[1]) : null,
    rewriteWarnings,
  };
};

const measureEmittedRustSize = (outDir) => {
  let totalBytes = 0;
  let fileCount = 0;
  let maxFileBytes = 0;
  let maxFile = "";
  const walk = (dir) => {
    for (const entry of fs.readdirSync(dir, { withFileTypes: true })) {
      if (entry.name === "target") continue;
      const p = path.join(dir, entry.name);
      if (entry.isDirectory()) walk(p);
      else if (entry.name.endsWith(".rs")) {
        const size = fs.statSync(p).size;
        totalBytes += size;
        fileCount += 1;
        if (size > maxFileBytes) {
          maxFileBytes = size;
          maxFile = path.relative(outDir, p);
        }
      }
    }
  };
  walk(outDir);
  return { totalBytes, fileCount, maxFileBytes, maxFile };
};

const checkStructuralSentinels = (outDir) => {
  const checks = [
    {
      name: "TCO loop lowering",
      file: "Purs_Test_TCO/src/lib.rs",
      regex: /\bloop\s*\{/,
    },
    {
      name: "ADT monomorphization",
      file: "Purs_Test_PureListCons100000/src/lib.rs",
      regex: /Mono_/,
    },
    {
      name: "Perceus reuse on persistent RBTree",
      file: "Purs_Test_RBTree/src/lib.rs",
      regex: /try_unwrap|make_mut|__purust_cell/,
    },
    {
      name: "Unboxed array pipeline",
      file: "Purs_Test_ArrayMap10000/src/lib.rs",
      regex: /Int32Array|IntArray|for\s+/,
    },
    {
      name: "Unboxed scalar record / numeric loop",
      file: "Purs_Test_NumNBody50/src/lib.rs",
      regex: /\bf64\b/,
    },
  ];
  const failures = [];
  for (const c of checks) {
    const p = path.join(outDir, c.file);
    if (!fs.existsSync(p)) {
      failures.push(`sentinel missing file: ${c.file} (${c.name})`);
      continue;
    }
    const content = fs.readFileSync(p, "utf8");
    if (!c.regex.test(content)) {
      failures.push(`sentinel failed (${c.name}): ${c.file} did not match ${c.regex}`);
    }
  }
  return failures;
};

export const canonicalLabel = (label) =>
  String(label)
    .replace(/\s*\([^)]*\)\s*:?\s*$/, "")
    .replace(/:$/, "");

export const parseBenchmarks = (stdout) => {
  const rowRe =
    /\(Test\)\s*\n\s*([^\n]+)\s*\n\s*\(Output & Warm-up\)\s*\n([\s\S]*?)\(Execution time - best of 10\)\s*\n\s*(\S+)\s+μs/g;
  const rows = [];
  for (const m of stdout.matchAll(rowRe)) {
    rows.push({
      label: canonicalLabel(m[1].trim()),
      us: Number(m[3]),
    });
  }
  return rows;
};

export const geoMean = (ratios) => {
  if (ratios.length === 0) return 0;
  const sumLog = ratios.reduce((acc, r) => acc + Math.log(Math.max(r, 1e-9)), 0);
  return Math.exp(sumLog / ratios.length);
};

// Cross-architecture runner speed normalization derived from the same-runner
// C11 -O3 macro-40 reference suite. Unlike a tiny register-only integer loop
// (which can auto-vectorize faster on x86_64 than ARM64 even on a slower VM),
// the 40 real C workloads reflect memory, branching, and allocation throughput.
export const computeMacro40RunnerScale = (cMacro40, baseline) => {
  if (!cMacro40 || !baseline) return 1.0;
  const baseCases = baseline.cases_us || {};
  const baseRatios = baseline.macro40_ratios_vs_c || {};
  const baseCMap = baseline.macro40_c_us || {};
  const ratios = [];
  for (const [label, cInfo] of Object.entries(cMacro40)) {
    const curCUs = cInfo?.us;
    if (typeof curCUs !== "number" || curCUs <= 0) continue;
    const baseCUs =
      typeof baseCMap[label] === "number" && baseCMap[label] > 0
        ? baseCMap[label]
        : typeof baseCases[label] === "number" && typeof baseRatios[label] === "number" && baseRatios[label] > 0
          ? baseCases[label] / baseRatios[label]
          : null;
    if (baseCUs && baseCUs > 0) ratios.push(curCUs / baseCUs);
  }
  if (ratios.length === 0) return 1.0;
  ratios.sort((a, b) => a - b);
  const mid = Math.floor(ratios.length / 2);
  const median = ratios.length % 2 === 1 ? ratios[mid] : (ratios[mid - 1] + ratios[mid]) / 2;
  return Number.isFinite(median) && median > 0 ? median : 1.0;
};

export const resolvePlatformBaseline = (baseline, currentPlatform) => {
  if (!baseline) return null;
  if (baseline.platforms && baseline.platforms[currentPlatform]) {
    return baseline.platforms[currentPlatform];
  }
  if (baseline.platform === currentPlatform) return baseline;
  return null;
};

export const evaluateBuildProfiles = ({ currentHost, relProf, warmProf, incProf, opts = {} }) => {
  const maxPrepareReleaseMs = opts.maxPrepareReleaseMs ?? 15000;
  const maxPrepareWarmMs = opts.maxPrepareWarmMs ?? 5000;
  const failures = [];

  if (relProf && typeof relProf.prepare_ms === "number" && relProf.prepare_ms > maxPrepareReleaseMs) {
    failures.push(`Layer 1: cold Release prepare_ms ${relProf.prepare_ms} ms > ${maxPrepareReleaseMs} ms`);
  }

  if (!warmProf || warmProf.status !== "completed") {
    failures.push("Layer 1: missing or incomplete --profile-build JSON in warm no-op compile");
  } else if (currentHost === "native") {
    if (warmProf.fast_path !== true) {
      failures.push(`Layer 1: warm no-op expected fast_path === true, got ${warmProf.fast_path}`);
    }
    if (typeof warmProf.cache_misses === "number" && warmProf.cache_misses !== 0) {
      failures.push(`Layer 1: warm no-op expected cache_misses === 0, got ${warmProf.cache_misses}`);
    }
    if (typeof warmProf.prepare_ms === "number" && warmProf.prepare_ms > maxPrepareWarmMs) {
      failures.push(`Layer 1: warm no-op prepare_ms ${warmProf.prepare_ms} ms > ${maxPrepareWarmMs} ms`);
    }
  }

  if (incProf !== undefined) {
    if (!incProf || incProf.status !== "completed") {
      failures.push("Layer 1: missing or incomplete --profile-build JSON in 1-file incremental compile");
    } else if (currentHost === "native") {
      if (incProf.fast_path !== true) {
        failures.push(`Layer 1: 1-file incremental literal edit expected fast_path === true, got ${incProf.fast_path}`);
      }
      if (typeof incProf.cache_misses === "number" && incProf.cache_misses !== 1) {
        failures.push(`Layer 1: 1-file incremental literal edit expected cache_misses === 1, got ${incProf.cache_misses}`);
      }
      if (typeof incProf.prepare_ms === "number" && incProf.prepare_ms > maxPrepareWarmMs) {
        failures.push(`Layer 1: 1-file incremental prepare_ms ${incProf.prepare_ms} ms > ${maxPrepareWarmMs} ms`);
      }
    }
  }

  return failures;
};

export const evaluateCalibratedGuard = ({
  evaluateMetric,
  thresholds,
  codeSize,
  baseline,
  platformBaseline,
  currentHost,
  relCompileMs,
  relCompileNorm,
  warmCompileMs,
  warmCompileNorm,
  allTotalMs,
  runtimeNorm,
  macro40GeomeanVsC,
  macro40TotalMs,
  opts = {},
}) => {
  const evaluations = {};
  const warnings = [];
  const failures = [];
  const sizeThresholds = {
    ...thresholds,
    code_size_warn_ratio: opts.codeSizeWarnRatio ?? thresholds.code_size_warn_ratio,
    code_size_fail_ratio: opts.codeSizeTotalMultiplier ?? thresholds.code_size_fail_ratio,
  };
  const maxFileThresholds = {
    ...thresholds,
    code_size_warn_ratio: opts.codeSizeWarnRatio ?? thresholds.code_size_warn_ratio,
    code_size_fail_ratio: opts.codeSizeMaxFileMultiplier ?? thresholds.code_size_fail_ratio,
  };

  if (baseline?.code_size) {
    const evTotal = evaluateMetric({
      name: "code_size_total",
      kind: "code_size",
      currentValue: codeSize.totalBytes,
      baselineValue: baseline.code_size.totalBytes,
      thresholds: sizeThresholds,
    });
    evaluations.code_size_total = evTotal;
    if (evTotal.status === "fail") failures.push(evTotal.reason);
    else if (evTotal.status === "warn") warnings.push(evTotal.reason);

    const evMax = evaluateMetric({
      name: "code_size_max_file",
      kind: "code_size",
      currentValue: codeSize.maxFileBytes,
      baselineValue: baseline.code_size.maxFileBytes,
      thresholds: maxFileThresholds,
    });
    evaluations.code_size_max_file = evMax;
    if (evMax.status === "fail") failures.push(`${evMax.reason} (${codeSize.maxFile})`);
    else if (evMax.status === "warn") warnings.push(`${evMax.reason} (${codeSize.maxFile})`);
  }

  let runtimeNeedsAb = false;
  let compileNeedsAb = false;
  const pass1RuntimeIssues = [];
  const pass1CompileIssues = [];

  if (platformBaseline) {
    const sameHost = !platformBaseline.compiler_host || platformBaseline.compiler_host === currentHost;
    if (sameHost && relCompileNorm != null && platformBaseline.compile_release_norm > 0) {
      const evComp = evaluateMetric({
        name: "compile_release_norm",
        kind: "compile",
        currentValue: relCompileNorm,
        baselineValue: platformBaseline.compile_release_norm,
        rawDelta: relCompileMs - (platformBaseline.compile_release_ms ?? 0),
        thresholds,
      });
      evaluations.compile_release_norm = evComp;
      if (evComp.needsAb) compileNeedsAb = true;
      if (evComp.status === "fail" || evComp.status === "warn") {
        pass1CompileIssues.push(evComp);
      }
    }
    if (sameHost && warmCompileNorm != null && platformBaseline.compile_warm_norm > 0) {
      const evWarm = evaluateMetric({
        name: "compile_warm_norm",
        kind: "compile",
        currentValue: warmCompileNorm,
        baselineValue: platformBaseline.compile_warm_norm,
        rawDelta: warmCompileMs - (platformBaseline.compile_warm_ms ?? 0),
        thresholds,
      });
      evaluations.compile_warm_norm = evWarm;
      if (evWarm.needsAb) compileNeedsAb = true;
      if (evWarm.status === "fail" || evWarm.status === "warn") {
        pass1CompileIssues.push(evWarm);
      }
    }
    if (macro40GeomeanVsC !== null && platformBaseline.macro40_geomean_vs_c > 0) {
      const baseGeo = platformBaseline.macro40_geomean_vs_c;
      const impliedMsDelta = (macro40GeomeanVsC / baseGeo - 1) * Math.max(macro40TotalMs || allTotalMs, 0);
      const evMacro = evaluateMetric({
        name: "macro40_geomean_vs_c",
        kind: "runtime",
        currentValue: macro40GeomeanVsC,
        baselineValue: baseGeo,
        rawDelta: impliedMsDelta,
        thresholds,
      });
      evaluations.macro40_geomean_vs_c = evMacro;
      if (evMacro.needsAb) runtimeNeedsAb = true;
      if (evMacro.status === "fail" || evMacro.status === "warn") {
        pass1RuntimeIssues.push(evMacro);
      }
    }
    if (runtimeNorm != null && platformBaseline.runtime_norm > 0) {
      const baseTotal = platformBaseline.all_total_ms ?? baseline?.all_total_ms ?? 0;
      const evRt = evaluateMetric({
        name: "runtime_norm",
        kind: "runtime",
        currentValue: runtimeNorm,
        baselineValue: platformBaseline.runtime_norm,
        rawDelta: allTotalMs - baseTotal,
        thresholds,
      });
      evaluations.runtime_norm = evRt;
      if (evRt.needsAb) runtimeNeedsAb = true;
      if (evRt.status === "fail" || evRt.status === "warn") {
        pass1RuntimeIssues.push(evRt);
      }
    }
  }

  return {
    evaluations,
    warnings,
    failures,
    runtimeNeedsAb,
    compileNeedsAb,
    pass1RuntimeIssues,
    pass1CompileIssues,
  };
};

export const evaluateAbComparison = (baseMap, candMap, opts = {}) => {
  const geomeanCap = opts.abGeomeanFailRatio ?? 1.05;
  const totalCap = opts.abTotalFailRatio ?? 1.05;
  const caseCap = opts.abCaseFailRatio ?? 1.75;
  const minBaseUs = opts.abCaseMinBaseUs ?? 150;
  const minDeltaUs = opts.abCaseMinDeltaUs ?? 1500;

  const shared = Object.keys(candMap).filter((k) => typeof baseMap[k] === "number" && baseMap[k] > 0 && candMap[k] > 0);
  const ratios = [];
  const caseFailures = [];
  let baseTotalUs = 0;
  let candTotalUs = 0;
  let worst = { label: "", ratio: 0, baseUs: 0, candUs: 0 };

  for (const label of shared) {
    const baseUs = baseMap[label];
    const candUs = candMap[label];
    baseTotalUs += baseUs;
    candTotalUs += candUs;
    const ratio = candUs / baseUs;
    ratios.push(ratio);
    if (ratio > worst.ratio) worst = { label, ratio: Number(ratio.toFixed(3)), baseUs, candUs };
    if (baseUs >= minBaseUs && ratio > caseCap && candUs - baseUs > minDeltaUs) {
      caseFailures.push(
        `Layer 2 Pass 2 (same-runner A/B case): ${label} ${candUs.toFixed(1)} us vs base ${baseUs.toFixed(1)} us (${ratio.toFixed(2)}x > ${caseCap}x)`,
      );
    }
  }

  const geomeanRatio = Number(geoMean(ratios).toFixed(4));
  const totalRatio = baseTotalUs > 0 ? Number((candTotalUs / baseTotalUs).toFixed(4)) : 1;
  const failures = [];
  if (shared.length > 0 && geomeanRatio > geomeanCap) {
    failures.push(`Layer 2 Pass 2 (same-runner A/B): G(candidate/base) = ${geomeanRatio}x > cap ${geomeanCap}x`);
  }
  if (shared.length > 0 && totalRatio > totalCap) {
    failures.push(
      `Layer 2 Pass 2 (same-runner A/B): total ${(candTotalUs / 1000).toFixed(2)} ms vs base ${(baseTotalUs / 1000).toFixed(2)} ms (${totalRatio}x > ${totalCap}x)`,
    );
  }
  failures.push(...caseFailures);
  return {
    casesCompared: shared.length,
    geomeanRatio,
    totalRatio,
    baseTotalMs: Number((baseTotalUs / 1000).toFixed(3)),
    candTotalMs: Number((candTotalUs / 1000).toFixed(3)),
    worst,
    failures,
  };
};

const clonePinnedPolypurs = (destination) => {
  const manifest = JSON.parse(fs.readFileSync(path.join(ROOT, "bootstrap-sources.json"), "utf8"));
  const pin = manifest.benchmark?.polypurs;
  if (!pin?.url || !pin?.rev) {
    throw new Error("bootstrap-sources.json is missing benchmark.polypurs url/rev pin");
  }
  fs.rmSync(destination, { recursive: true, force: true });
  fs.mkdirSync(destination, { recursive: true });
  const git = (args) => {
    const res = runCmd("git", ["-C", destination, ...args], { timeout: 180000 });
    if (res.status !== 0) throw new Error(`git ${args.join(" ")} failed:\n${res.stderr || res.stdout}`);
    return res.stdout.trim();
  };
  git(["init", "-q"]);
  git(["remote", "add", "origin", pin.url]);
  git(["fetch", "--depth", "1", "origin", pin.rev]);
  git(["checkout", "-q", "FETCH_HEAD"]);
  const actual = git(["rev-parse", "HEAD"]);
  if (actual !== pin.rev) {
    throw new Error(`Cloned polypurs revision ${actual} != pinned ${pin.rev}`);
  }
  return destination;
};

const mergeBestOfRuns = (runMaps) => {
  const merged = {};
  for (const m of runMaps) {
    for (const [k, v] of Object.entries(m)) {
      if (typeof merged[k] !== "number" || v < merged[k]) merged[k] = v;
    }
  }
  return merged;
};

const formatProbeSummary = (m) =>
  m
    ? {
        profile: m.profile,
        probeKind: m.probeKind,
        rawMedianMs: m.rawMedianMs,
        probeMedianMs: m.probeMedianMs,
        normMedianRatio: m.normMedianRatio,
        maxProbeDrift: m.maxProbeDrift,
        probeStable: m.probeStable,
      }
    : null;

async function main() {
  const opts = parseArgs(process.argv.slice(2));
  const failures = [];
  const warnings = [];
  const polypursDir = opts.clonePolypurs ? clonePinnedPolypurs(opts.clonePolypurs) : opts.polypurs;
  const cal = await loadUniversalCalibrator(polypursDir);
  const { runUniversalProbe, measureInterleaved, runPairedAB, evaluateMetric, DEFAULT_THRESHOLDS } = cal;
  const { work, entryModule, isUnified, expectedCount } = prepareWorkspace(polypursDir, opts.libRoot);

  try {
    const currentPlatform = `${os.platform()}-${os.arch()}`;
    const currentHost = opts.bin.endsWith(".js") ? "js" : "native";
    const probeCacheDir = path.join(work, "probe-cache");
    const initProbe = runUniversalProbe({ rounds: 1, cacheDir: probeCacheDir });

    console.log(`[bench-guard] purust:   ${opts.bin} (host=${currentHost}, platform=${currentPlatform})`);
    if (opts.baseCompiler) {
      console.log(`[bench-guard] base:     ${opts.baseCompiler} (abOnAlert=${opts.abOnAlert})`);
    }
    console.log(
      `[bench-guard] polypurs: ${polypursDir} (entry: ${entryModule}, ${expectedCount} cases, probe=${initProbe.kind} cpu=${Number(initProbe.cpu_ms).toFixed(1)}ms mem=${Number(initProbe.mem_ms).toFixed(1)}ms)`,
    );

    // 1. Cold Release compile with --profile-build, interleaved with universal C11 probe.
    // `work` is a fresh temporary directory, so omitting `--force` keeps step 1 100% cold
    // while populating `.purust-cache` + `global-state.bin` for the native warm/incremental checks.
    const relOut = path.join(work, "out-release");
    const relMeasured = measureInterleaved(
      () => {
        const res = invokePurust(
          opts.bin,
          ["--spago", "--main", entryModule, "--out", relOut, "--profile-build"],
          work,
          180000,
        );
        if (res.status !== 0) {
          throw new Error(`Cold Release compile failed:\n${res.stderr}\n${res.stdout}`);
        }
        const parsed = parseCompileOutput(res.stderr);
        const compileMs = Math.round(parsed.profile?.total_ms ?? res.wallMs);
        return { elapsedMs: compileMs, payload: { res, parsed, compileMs } };
      },
      { profile: "composite", rounds: 1, warmup: 0, cacheDir: probeCacheDir },
    );
    const { parsed: relParsed, compileMs: relCompileMs } = relMeasured.payload;
    const relProf = relParsed.profile;
    if (!relProf || relProf.status !== "completed") {
      failures.push("Layer 1: missing or incomplete --profile-build JSON in Release compile");
    }
    if (relParsed.rewriteWarnings > 0) {
      failures.push(`Layer 1: ${relParsed.rewriteWarnings} rewrite-limit warning(s) emitted`);
    }
    if (relProf && relProf.modules < 200) {
      failures.push(`Layer 1: expected >= 200 emitted modules for ${entryModule}, got ${relProf.modules}`);
    }

    const slowestMod = relProf?.slowest_modules?.[0] ?? { name: "?", ms: 0 };
    if (relCompileMs > opts.maxCompileReleaseMs) {
      failures.push(`Layer 2: cold Release compile ${relCompileMs} ms > ${opts.maxCompileReleaseMs} ms`);
    }
    if (slowestMod.ms > opts.maxSingleModuleMs) {
      failures.push(
        `Layer 2: slowest module ${slowestMod.name} took ${slowestMod.ms} ms > ${opts.maxSingleModuleMs} ms`,
      );
    }

    // 2. Warm incremental no-op run (mtime preservation + --profile-build + universal probe interleaved)
    const sampleFile = path.join(relOut, "src/main.rs");
    const mtimeBefore = fs.statSync(sampleFile).mtimeMs;
    const warmMeasured = measureInterleaved(
      () => {
        const res = invokePurust(
          opts.bin,
          ["--spago", "--main", entryModule, "--out", relOut, "--profile-build"],
          work,
          120000,
        );
        return { elapsedMs: Math.round(res.wallMs), payload: res };
      },
      { profile: "composite", rounds: 1, warmup: 0, cacheDir: probeCacheDir },
    );
    const warmRes = warmMeasured.payload;
    let warmProf = null;
    if (warmRes.status !== 0) {
      failures.push(`Layer 1: warm incremental compile failed: ${warmRes.stderr}`);
    } else {
      warmProf = parseCompileOutput(warmRes.stderr).profile;
      const mtimeAfter = fs.statSync(sampleFile).mtimeMs;
      if (mtimeAfter !== mtimeBefore) {
        failures.push("Layer 1: warm incremental no-op modified unchanged src/main.rs mtime");
      }
      const warmMs = Math.round(warmRes.wallMs);
      if (warmMs > opts.maxCompileWarmMs) {
        failures.push(`Layer 2: warm incremental compile ${warmMs} ms > ${opts.maxCompileWarmMs} ms`);
      }
    }
    const warmCompileMs = Math.round(warmRes.wallMs);

    // 3. Optional --dev cold compile (interleaved with universal probe)
    let devCompileMs = null;
    let devMeasured = null;
    if (!opts.skipDevRun) {
      const devOut = path.join(work, "out-dev");
      devMeasured = measureInterleaved(
        () => {
          const res = invokePurust(
            opts.bin,
            ["--dev", "--spago", "--main", entryModule, "--out", devOut, "--output", path.join(work, "out-dev-cache"), "--profile-build"],
            work,
            180000,
          );
          return { elapsedMs: Math.round(res.wallMs), payload: res };
        },
        { profile: "composite", rounds: 1, warmup: 0, cacheDir: probeCacheDir },
      );
      const devRes = devMeasured.payload;
      if (devRes.status !== 0) {
        failures.push(`Layer 1: --dev compile failed: ${devRes.stderr}`);
      } else {
        devCompileMs = Math.round(devRes.wallMs);
        if (devCompileMs > opts.maxCompileDevMs) {
          failures.push(`Layer 2: --dev compile ${devCompileMs} ms > ${opts.maxCompileDevMs} ms`);
        }
      }
      fs.rmSync(devOut, { recursive: true, force: true });
      fs.rmSync(path.join(work, "out-dev-cache"), { recursive: true, force: true });
    }

    // 4. Emitted Rust code size & structural sentinels
    const codeSize = measureEmittedRustSize(relOut);
    failures.push(...checkStructuralSentinels(relOut));

    // 5. Cargo release build + interleaved AppWip runtime run + exact oracle validation
    const cargoRes = runCmd("cargo", ["build", "--release"], {
      cwd: relOut,
      timeout: opts.maxCargoBuildMs + 60000,
    });
    if (cargoRes.status !== 0) {
      throw new Error(`cargo build --release failed:\n${cargoRes.stderr}`);
    }
    const cargoBuildMs = Math.round(cargoRes.wallMs);
    if (cargoBuildMs > opts.maxCargoBuildMs) {
      failures.push(`Layer 2: cargo build --release ${cargoBuildMs} ms > ${opts.maxCargoBuildMs} ms`);
    }

    const binPath = path.join(relOut, "target/release/purust_output");
    const runMeasured = measureInterleaved(
      () => {
        const res = runCmd(binPath, [], { cwd: work, timeout: 180000 });
        if (res.status !== 0) {
          throw new Error(`${entryModule} binary failed (exit ${res.status}):\n${res.stderr}`);
        }
        const parsedRows = parseBenchmarks(res.stdout);
        const totalMs = parsedRows.reduce((s, r) => s + r.us, 0) / 1000;
        return { elapsedMs: totalMs, payload: { runRes: res, rows: parsedRows, totalMs } };
      },
      { profile: "composite", rounds: 1, warmup: 0, cacheDir: probeCacheDir },
    );
    const { runRes, rows, totalMs: allTotalMs } = runMeasured.payload;

    const validatePy = path.join(polypursDir, "bin/benchmark/validate.py");
    const valArgs = isUnified
      ? [validatePy, "--mode", "pure", "--runtime", "rust", "--wip-included"]
      : [validatePy, "--mode", "pure"];
    const valRes = runCmd("python3", valArgs, {
      cwd: polypursDir,
      input: runRes.stdout,
      timeout: 60000,
    });
    if (valRes.status !== 0) {
      failures.push(`Layer 1: oracle validation failed:\n${valRes.stderr}`);
    } else if (isUnified) {
      const expectedRe = new RegExp(`\\b${expectedCount} expected \\S+ results and timings verified\\b`);
      if (!expectedRe.test(valRes.stderr)) {
        failures.push(`Layer 1: incomplete oracle validation output:\n${valRes.stderr}`);
      }
    } else if (!valRes.stderr.includes("14 expected core results") || !valRes.stderr.includes("129 excluded WIP results")) {
      failures.push(`Layer 1: incomplete oracle validation output:\n${valRes.stderr}`);
    }

    if (rows.length !== expectedCount) {
      failures.push(`Layer 1: expected ${expectedCount} parsed benchmarks, got ${rows.length}`);
    }
    const benchMap = Object.fromEntries(rows.map((r) => [r.label, r.us]));

    // 6. C11 -O3 macro40 reference + Rust micro-loop calibration
    const rustCal = calibrateRustRunner(work);
    const cMacro40 = runMacro40CReference(polypursDir, work);

    let macro40GeomeanVsC = null;
    let macro40TotalMs = 0;
    const macro40Ratios = {};
    if (cMacro40) {
      const ratios = [];
      for (const [label, cInfo] of Object.entries(cMacro40)) {
        if (typeof benchMap[label] === "number" && cInfo.us > 0) {
          const ratio = benchMap[label] / cInfo.us;
          macro40Ratios[label] = Number(ratio.toFixed(4));
          ratios.push(ratio);
          macro40TotalMs += benchMap[label] / 1000;
        }
      }
      macro40GeomeanVsC = Number(geoMean(ratios).toFixed(4));
    }

    // 6b. 1-file incremental Release literal edit on entry module (run after runtime
    // validation so relOut/binPath stay untouched during oracle & ABBA checks).
    const entrySrcPath = path.join(work, "src", `${entryModule}.purs`);
    let incProf = null;
    let incCompileMs = null;
    if (fs.existsSync(entrySrcPath)) {
      const origEntrySrc = fs.readFileSync(entrySrcPath, "utf8");
      const editedEntrySrc = origEntrySrc.replace(/"([^"\n\\]{4,})"/, '"$1 [inc]"');
      if (editedEntrySrc !== origEntrySrc) {
        try {
          fs.writeFileSync(entrySrcPath, editedEntrySrc, "utf8");
          const incRes = invokePurust(
            opts.bin,
            ["--spago", "--main", entryModule, "--out", relOut, "--profile-build"],
            work,
            120000,
          );
          incCompileMs = Math.round(incRes.wallMs);
          if (incRes.status !== 0) {
            failures.push(`Layer 1: 1-file incremental literal compile failed: ${incRes.stderr}`);
          } else {
            incProf = parseCompileOutput(incRes.stderr).profile;
            if (incCompileMs > opts.maxCompileWarmMs) {
              failures.push(`Layer 2: 1-file incremental compile ${incCompileMs} ms > ${opts.maxCompileWarmMs} ms`);
            }
          }
        } finally {
          fs.writeFileSync(entrySrcPath, origEntrySrc, "utf8");
        }
      }
    }
    failures.push(...evaluateBuildProfiles({ currentHost, relProf, warmProf, incProf, opts }));

    const existingBaseline = fs.existsSync(BASELINE_PATH)
      ? JSON.parse(fs.readFileSync(BASELINE_PATH, "utf8"))
      : null;

    if (opts.writeBaseline) {
      const existingPlatforms = existingBaseline?.platforms ? { ...existingBaseline.platforms } : {};
      existingPlatforms[currentPlatform] = {
        generated_at: new Date().toISOString().slice(0, 10),
        compiler_host: currentHost,
        universal_probe: {
          kind: initProbe.kind,
          cpu_ms: Number(initProbe.cpu_ms),
          mem_ms: Number(initProbe.mem_ms),
          composite_ms: Number(initProbe.composite_ms),
        },
        compile_release_ms: relCompileMs,
        compile_release_prepare_ms: relProf?.prepare_ms ?? null,
        compile_release_norm: relMeasured.normMedianRatio,
        compile_warm_ms: warmCompileMs,
        compile_warm_prepare_ms: warmProf?.prepare_ms ?? null,
        compile_warm_fast_path: warmProf?.fast_path ?? null,
        compile_warm_norm: warmMeasured.normMedianRatio,
        compile_inc_literal_ms: incCompileMs,
        compile_inc_literal_prepare_ms: incProf?.prepare_ms ?? null,
        compile_inc_literal_fast_path: incProf?.fast_path ?? null,
        compile_dev_ms: devCompileMs,
        compile_dev_norm: devMeasured ? devMeasured.normMedianRatio : null,
        cargo_build_release_ms: cargoBuildMs,
        rust_cal_ms: rustCal.cal_ms,
        all_total_ms: Number(allTotalMs.toFixed(3)),
        runtime_norm: runMeasured.normMedianRatio,
        macro40_geomean_vs_c: macro40GeomeanVsC,
        macro40_ratios_vs_c: macro40Ratios,
        cases_us: Object.fromEntries(rows.map((r) => [r.label, Number(r.us.toFixed(3))])),
      };
      const baselineOut = {
        generated_at: new Date().toISOString().slice(0, 10),
        platform: currentPlatform,
        compiler_host: currentHost,
        modules: relProf?.modules ?? 0,
        expected_cases: expectedCount,
        code_size: codeSize,
        universal_probe: existingPlatforms[currentPlatform].universal_probe,
        compile_release_ms: relCompileMs,
        compile_release_prepare_ms: relProf?.prepare_ms ?? null,
        compile_release_norm: relMeasured.normMedianRatio,
        compile_warm_ms: warmCompileMs,
        compile_warm_prepare_ms: warmProf?.prepare_ms ?? null,
        compile_warm_fast_path: warmProf?.fast_path ?? null,
        compile_warm_norm: warmMeasured.normMedianRatio,
        compile_inc_literal_ms: incCompileMs,
        compile_inc_literal_prepare_ms: incProf?.prepare_ms ?? null,
        compile_inc_literal_fast_path: incProf?.fast_path ?? null,
        compile_dev_ms: devCompileMs,
        compile_dev_norm: devMeasured ? devMeasured.normMedianRatio : null,
        rust_cal_ms: rustCal.cal_ms,
        rust_cal_checksum: rustCal.checksum,
        all_total_ms: Number(allTotalMs.toFixed(3)),
        runtime_norm: runMeasured.normMedianRatio,
        macro40_geomean_vs_c: macro40GeomeanVsC,
        macro40_ratios_vs_c: macro40Ratios,
        cases_us: Object.fromEntries(rows.map((r) => [r.label, Number(r.us.toFixed(3))])),
        platforms: existingPlatforms,
      };
      fs.writeFileSync(BASELINE_PATH, JSON.stringify(baselineOut, null, 2) + "\n", "utf8");
      console.log(`[bench-guard] Wrote baseline to ${BASELINE_PATH} (platform=${currentPlatform})`);
    }

    let scale = 1.0;
    let baseline = fs.existsSync(BASELINE_PATH) ? JSON.parse(fs.readFileSync(BASELINE_PATH, "utf8")) : null;
    const platformBaseline = resolvePlatformBaseline(baseline, currentPlatform);
    const timingBaseline = platformBaseline ?? baseline;
    let evaluations = {};
    let abComparison = null;
    let compileAbResult = null;
    let pass2Triggered = false;

    if (baseline) {
      const guardEval = evaluateCalibratedGuard({
        evaluateMetric,
        thresholds: DEFAULT_THRESHOLDS,
        codeSize,
        baseline,
        platformBaseline,
        currentHost,
        relCompileMs,
        relCompileNorm: relMeasured.normMedianRatio,
        warmCompileMs,
        warmCompileNorm: warmMeasured.normMedianRatio,
        allTotalMs,
        runtimeNorm: runMeasured.normMedianRatio,
        macro40GeomeanVsC,
        macro40TotalMs,
        opts,
      });
      evaluations = guardEval.evaluations;
      warnings.push(...guardEval.warnings);
      failures.push(...guardEval.failures);

      // Cross-platform fallback ceilings when no same-platform timing baseline is present
      if (!platformBaseline) {
        if (macro40GeomeanVsC !== null && baseline.macro40_geomean_vs_c) {
          const capGeo = Number((baseline.macro40_geomean_vs_c * opts.macroGeomeanMultiplier).toFixed(3));
          if (macro40GeomeanVsC > capGeo) {
            failures.push(
              `Layer 2 (cross-arch macro40): G(purust/C) = ${macro40GeomeanVsC}x > cap ${capGeo}x (baseline ${baseline.macro40_geomean_vs_c}x)`,
            );
          }
        }
      }

      // Per-case anti-explosion checks against timingBaseline
      if (macro40GeomeanVsC !== null && timingBaseline?.macro40_ratios_vs_c && cMacro40) {
        for (const [label, cInfo] of Object.entries(cMacro40)) {
          const baseRatio = timingBaseline.macro40_ratios_vs_c?.[label];
          const curUs = benchMap[label];
          if (!baseRatio || typeof curUs !== "number" || cInfo.us < opts.macroCaseMinCUs) continue;
          const curRatio = curUs / cInfo.us;
          const expectedUs = cInfo.us * baseRatio;
          if (curRatio > baseRatio * opts.macroCaseMultiplier && curUs - expectedUs > opts.macroCaseMinDeltaUs) {
            failures.push(
              `Layer 2 (macro40 case): ${label} ratio ${curRatio.toFixed(2)}x/C vs baseline ${baseRatio.toFixed(2)}x/C (${curUs.toFixed(1)} us vs C ${cInfo.us.toFixed(1)} us)`,
            );
          }
        }
      }

      const rustScale = timingBaseline?.rust_cal_ms > 0 ? rustCal.cal_ms / timingBaseline.rust_cal_ms : 1.0;
      const cMacroScale = computeMacro40RunnerScale(cMacro40, timingBaseline);
      scale = Math.min(4.0, Math.max(1.0, rustScale, cMacroScale));
      const baseTotalMs = timingBaseline?.all_total_ms ?? timingBaseline?.all143_total_ms;
      if (baseTotalMs > 0) {
        const totalCapMs = baseTotalMs * scale * opts.totalMultiplier;
        if (allTotalMs > totalCapMs) {
          failures.push(
            `Layer 2 (${entryModule} ${expectedCount}): total ${allTotalMs.toFixed(2)} ms > cap ${totalCapMs.toFixed(2)} ms (baseline ${baseTotalMs} ms * scale ${scale.toFixed(2)} * ${opts.totalMultiplier})`,
          );
        }
      }
      const baseCasesUs = Object.fromEntries(
        Object.entries(timingBaseline?.cases_us || baseline.cases_us || {}).map(([k, v]) => [canonicalLabel(k), v]),
      );
      const missingBaseCases = rows.filter((r) => typeof baseCasesUs[r.label] !== "number").map((r) => r.label);
      if (Object.keys(baseCasesUs).length > 0 && missingBaseCases.length > 0) {
        failures.push(
          `Layer 1 (baseline coverage): missing ${missingBaseCases.length} benchmark(s) in baseline.cases_us (${missingBaseCases.slice(0, 5).join(", ")})`,
        );
      }
      for (const r of rows) {
        const baseUs = baseCasesUs[r.label];
        if (typeof baseUs !== "number" || baseUs < opts.caseMinBaselineUs) continue;
        const scaledBase = baseUs * scale;
        if (r.us > scaledBase * opts.caseMultiplier && r.us - scaledBase > opts.caseMinDeltaUs) {
          failures.push(
            `Layer 2 (case explosion): ${r.label} took ${r.us.toFixed(1)} us vs calibrated baseline ${scaledBase.toFixed(1)} us (${(r.us / scaledBase).toFixed(2)}x)`,
          );
        }
      }

      // Layer 2 Pass 2: conditional paired interleaved ABBA escalation
      const shouldRunPass2 =
        opts.baseCompiler &&
        fs.existsSync(opts.baseCompiler) &&
        (!opts.abOnAlert || guardEval.runtimeNeedsAb || guardEval.compileNeedsAb);

      let runtimeAbHandled = false;
      let compileAbHandled = false;

      if (shouldRunPass2) {
        pass2Triggered = true;
        console.log(
          `[bench-guard] Pass 2 ABBA escalation triggered (abOnAlert=${opts.abOnAlert}, runtimeAlert=${guardEval.runtimeNeedsAb}, compileAlert=${guardEval.compileNeedsAb})`,
        );
        const baseOut = path.join(work, "out-base");
        const baseCache = path.join(work, "out-base-cache");
        const baseCompile = invokePurust(
          opts.baseCompiler,
          ["--spago", "--main", entryModule, "--out", baseOut, "--output", baseCache, "--force", "--profile-build"],
          work,
          180000,
        );
        if (baseCompile.status === 0) {
          const baseProf = parseCompileOutput(baseCompile.stderr).profile;
          const baseCompileMs = Math.round(baseProf?.total_ms ?? baseCompile.wallMs);

          if (guardEval.compileNeedsAb) {
            const abCompOutBase = path.join(work, "out-ab-comp-base");
            const abCompOutHead = path.join(work, "out-ab-comp-head");
            const compAb = runPairedAB(
              () => {
                fs.rmSync(abCompOutBase, { recursive: true, force: true });
                const r = invokePurust(
                  opts.baseCompiler,
                  ["--spago", "--main", entryModule, "--out", abCompOutBase, "--output", path.join(work, "ab-cache-b"), "--force", "--profile-build"],
                  work,
                  180000,
                );
                if (r.status !== 0) throw new Error(`ABBA base compile failed: ${r.stderr}`);
                return { elapsedMs: Math.round(parseCompileOutput(r.stderr).profile?.total_ms ?? r.wallMs), payload: null };
              },
              () => {
                fs.rmSync(abCompOutHead, { recursive: true, force: true });
                const r = invokePurust(
                  opts.bin,
                  ["--spago", "--main", entryModule, "--out", abCompOutHead, "--output", path.join(work, "ab-cache-h"), "--force", "--profile-build"],
                  work,
                  180000,
                );
                if (r.status !== 0) throw new Error(`ABBA head compile failed: ${r.stderr}`);
                return { elapsedMs: Math.round(parseCompileOutput(r.stderr).profile?.total_ms ?? r.wallMs), payload: null };
              },
              { pairs: 3, warmupPairs: 0 },
            );
            fs.rmSync(abCompOutBase, { recursive: true, force: true });
            fs.rmSync(abCompOutHead, { recursive: true, force: true });
            const compVerdict = evaluateMetric({
              name: "compile_release_abba",
              kind: "compile",
              currentValue: relMeasured.normMedianRatio,
              baselineValue: platformBaseline?.compile_release_norm ?? relMeasured.normMedianRatio,
              thresholds: DEFAULT_THRESHOLDS,
              abResult: compAb,
            });
            evaluations.compile_release_abba = compVerdict;
            compileAbResult = { ...compAb, verdict: compVerdict };
            compileAbHandled = true;
            if (compVerdict.status === "fail") {
              failures.push(`Layer 2 Pass 2 (compile ABBA): ${compVerdict.reason}`);
            } else {
              console.log(`[bench-guard] Pass 2 compile ABBA cleared alert: ${compVerdict.reason}`);
            }
          }

          if (guardEval.runtimeNeedsAb || !opts.abOnAlert) {
            const baseCargo = runCmd("cargo", ["build", "--release"], { cwd: baseOut, timeout: opts.maxCargoBuildMs + 60000 });
            if (baseCargo.status === 0) {
              const baseBin = path.join(baseOut, "target/release/purust_output");
              const baseMaps = [];
              const headMaps = [];
              const runOne = (exe, sink) => {
                const r = runCmd(exe, [], { cwd: work, timeout: 180000 });
                if (r.status !== 0) throw new Error(`ABBA run failed (${exe}): ${r.stderr}`);
                const rRows = parseBenchmarks(r.stdout);
                const rMap = Object.fromEntries(rRows.map((x) => [x.label, x.us]));
                sink.push(rMap);
                const totMs = rRows.reduce((s, x) => s + x.us, 0) / 1000;
                return { elapsedMs: totMs, payload: rMap };
              };
              const rtAb = runPairedAB(
                () => runOne(baseBin, baseMaps),
                () => runOne(binPath, headMaps),
                { pairs: DEFAULT_THRESHOLDS.ab_pairs, warmupPairs: DEFAULT_THRESHOLDS.ab_warmup_pairs },
              );
              const rtVerdict = evaluateMetric({
                name: "runtime_abba",
                kind: "runtime",
                currentValue: runMeasured.normMedianRatio,
                baselineValue: platformBaseline?.runtime_norm ?? runMeasured.normMedianRatio,
                thresholds: DEFAULT_THRESHOLDS,
                abResult: rtAb,
              });
              evaluations.runtime_abba = rtVerdict;
              const baseMerged = mergeBestOfRuns(baseMaps);
              const candMerged = mergeBestOfRuns([benchMap, ...headMaps]);
              const evalAb = evaluateAbComparison(baseMerged, candMerged, opts);
              abComparison = {
                ...evalAb,
                pairedAbba: {
                  pairs: rtAb.pairs,
                  baseMedianMs: rtAb.baseMedianMs,
                  headMedianMs: rtAb.headMedianMs,
                  deltaMs: rtAb.deltaMs,
                  pairedMedianRatio: rtAb.pairedMedianRatio,
                  verdict: rtVerdict,
                },
                baseCompileReleaseMs: baseCompileMs,
                candCompileReleaseMs: relCompileMs,
              };
              runtimeAbHandled = true;
              if (rtVerdict.status === "fail") {
                failures.push(`Layer 2 Pass 2 (runtime ABBA): ${rtVerdict.reason}`);
              } else {
                console.log(`[bench-guard] Pass 2 runtime ABBA cleared alert: ${rtVerdict.reason}`);
              }
              if (evalAb.failures.length > 0 && rtVerdict.status === "fail") {
                failures.push(...evalAb.failures);
              }
            }
          }
        }
        fs.rmSync(baseOut, { recursive: true, force: true });
        fs.rmSync(baseCache, { recursive: true, force: true });
      }

      // Apply Pass 1 issues that were NOT resolved by Pass 2 ABBA
      if (!runtimeAbHandled) {
        for (const ev of guardEval.pass1RuntimeIssues) {
          if (ev.status === "fail") failures.push(ev.reason);
          else if (ev.status === "warn") warnings.push(ev.reason);
        }
      }
      if (!compileAbHandled) {
        for (const ev of guardEval.pass1CompileIssues) {
          if (ev.status === "fail") failures.push(ev.reason);
          else if (ev.status === "warn") warnings.push(ev.reason);
        }
      }
    }

    const report = {
      ok: failures.length === 0,
      platform: currentPlatform,
      compiler_host: currentHost,
      modules: relProf?.modules ?? 0,
      universal_probe: {
        kind: initProbe.kind,
        cpu_ms: Number(initProbe.cpu_ms),
        mem_ms: Number(initProbe.mem_ms),
        composite_ms: Number(initProbe.composite_ms),
      },
      compile_release_ms: relCompileMs,
      compile_release_prepare_ms: relProf?.prepare_ms ?? null,
      compile_release_probe: formatProbeSummary(relMeasured),
      compile_warm_ms: warmCompileMs,
      compile_warm_prepare_ms: warmProf?.prepare_ms ?? null,
      compile_warm_fast_path: warmProf?.fast_path ?? null,
      compile_warm_probe: formatProbeSummary(warmMeasured),
      compile_inc_literal_ms: incCompileMs,
      compile_inc_literal_prepare_ms: incProf?.prepare_ms ?? null,
      compile_inc_literal_fast_path: incProf?.fast_path ?? null,
      compile_dev_ms: devCompileMs,
      compile_dev_probe: formatProbeSummary(devMeasured),
      slowest_module: slowestMod,
      cargo_build_release_ms: cargoBuildMs,
      code_size: codeSize,
      oracles_validated: rows.length,
      expected_cases: expectedCount,
      all_total_ms: Number(allTotalMs.toFixed(3)),
      runtime_probe: formatProbeSummary(runMeasured),
      macro40_geomean_vs_c: macro40GeomeanVsC,
      macro40_ratios_vs_c: macro40Ratios,
      cases_us: Object.fromEntries(rows.map((r) => [r.label, Number(r.us.toFixed(3))])),
      rust_cal_ms: rustCal.cal_ms,
      runner_scale: Number(scale.toFixed(3)),
      same_platform_baseline: Boolean(platformBaseline),
      pass2_triggered: pass2Triggered,
      evaluations,
      ab_comparison: abComparison,
      compile_ab: compileAbResult,
      warnings,
      failures,
    };

    const baseTotalDisplay = timingBaseline ? (timingBaseline.all_total_ms ?? timingBaseline.all143_total_ms) : null;
    const baseMacroGeoDisplay = timingBaseline?.macro40_geomean_vs_c ?? null;
    const md = [
      `## purust CI Benchmark Guard (${report.ok ? "PASS" : "FAIL"})`,
      "",
      "| Metric | Measured | Cap / Baseline |",
      "| --- | ---: | ---: |",
      `| Universal probe (\`${initProbe.kind}\`, \`${currentPlatform}\`) | cpu ${Number(initProbe.cpu_ms).toFixed(1)} ms, mem ${Number(initProbe.mem_ms).toFixed(1)} ms | composite ${Number(initProbe.composite_ms).toFixed(1)} ms |`,
      `| Modules compiled (\`${entryModule}\`) | ${report.modules} | >= 200 |`,
      `| Cold Release \`purust\` compile | ${report.compile_release_ms} ms (prepare ${relProf?.prepare_ms ?? "?"} ms, norm ${relMeasured.normMedianRatio.toFixed(2)}x) | <= ${opts.maxCompileReleaseMs} ms (prepare <= ${opts.maxPrepareReleaseMs} ms)${platformBaseline?.compile_release_norm ? ` (base norm ${platformBaseline.compile_release_norm.toFixed(2)}x, +15% fail)` : ""} |`,
      `| Slowest single module (\`${slowestMod.name}\`) | ${slowestMod.ms} ms | <= ${opts.maxSingleModuleMs} ms |`,
      `| Warm incremental no-op | ${report.compile_warm_ms} ms (prepare ${warmProf?.prepare_ms ?? "?"} ms, fast_path=${warmProf?.fast_path ?? "?"}, norm ${warmMeasured.normMedianRatio.toFixed(2)}x) | <= ${opts.maxCompileWarmMs} ms (mtime preserved, prepare <= ${opts.maxPrepareWarmMs} ms) |`,
      ...(incCompileMs !== null ? [`| 1-file incremental literal edit | ${incCompileMs} ms (prepare ${incProf?.prepare_ms ?? "?"} ms, fast_path=${incProf?.fast_path ?? "?"}, misses=${incProf?.cache_misses ?? "?"}) | <= ${opts.maxCompileWarmMs} ms (fast_path=true, misses=1, prepare <= ${opts.maxPrepareWarmMs} ms) |`] : []),
      ...(devCompileMs !== null ? [`| Cold \`--dev\` compile | ${devCompileMs} ms (norm ${devMeasured.normMedianRatio.toFixed(2)}x) | <= ${opts.maxCompileDevMs} ms |`] : []),
      `| \`cargo build --release\` | ${report.cargo_build_release_ms} ms | <= ${opts.maxCargoBuildMs} ms |`,
      `| Emitted Rust size | ${(codeSize.totalBytes / 1024).toFixed(1)} KiB (${codeSize.fileCount} files) | ${baseline ? `base ${(baseline.code_size.totalBytes / 1024).toFixed(1)} KiB (+2% warn / +5% fail)` : "baseline written"} |`,
      `| Exact oracle validation | ${rows.length}/${expectedCount} | ${expectedCount}/${expectedCount} |`,
      `| \`${entryModule}\` ${expectedCount} total runtime | ${allTotalMs.toFixed(2)} ms (norm ${runMeasured.normMedianRatio.toFixed(4)}x) | ${timingBaseline ? `base ${baseTotalDisplay} ms${platformBaseline?.runtime_norm ? ` (norm ${platformBaseline.runtime_norm.toFixed(4)}x, +10% fail)` : ` (scale ${scale.toFixed(2)}x)`}` : "baseline written"} |`,
      ...(macro40GeomeanVsC !== null
        ? [`| Macro-40 same-runner \`G(purust/C -O3)\` | ${macro40GeomeanVsC}x | ${baseMacroGeoDisplay ? `base ${baseMacroGeoDisplay}x (${platformBaseline ? "+5% warn / +10% fail" : `cap ${(baseMacroGeoDisplay * opts.macroGeomeanMultiplier).toFixed(2)}x`})` : "baseline written"} |`]
        : []),
      ...(abComparison?.pairedAbba
        ? [
            `| Pass 2 paired ABBA runtime (${abComparison.pairedAbba.pairs} pairs) | ${abComparison.pairedAbba.pairedMedianRatio.toFixed(4)}x (${abComparison.pairedAbba.baseMedianMs} ms -> ${abComparison.pairedAbba.headMedianMs} ms) | <= 1.05x (${abComparison.pairedAbba.verdict.status.toUpperCase()}) |`,
          ]
        : []),
      ...(compileAbResult
        ? [
            `| Pass 2 paired ABBA compile (${compileAbResult.pairs} pairs) | ${compileAbResult.pairedMedianRatio.toFixed(4)}x (${compileAbResult.baseMedianMs} ms -> ${compileAbResult.headMedianMs} ms) | <= 1.05x (${compileAbResult.verdict.status.toUpperCase()}) |`,
          ]
        : []),
      "",
      ...(warnings.length ? ["### Warnings", ...warnings.map((w) => `- ${w}`), ""] : []),
      ...(failures.length ? ["### Failures", ...failures.map((f) => `- ${f}`), ""] : []),
    ].join("\n");

    console.log("\n" + md);
    if (opts.summaryFile) {
      fs.appendFileSync(opts.summaryFile, md + "\n", "utf8");
    }
    if (opts.jsonOut) {
      fs.mkdirSync(path.dirname(opts.jsonOut), { recursive: true });
      fs.writeFileSync(opts.jsonOut, JSON.stringify(report, null, 2) + "\n", "utf8");
    }
    if (failures.length > 0 && !opts.warnOnly) {
      process.exitCode = 1;
    }
  } finally {
    fs.rmSync(work, { recursive: true, force: true });
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  await main();
}
