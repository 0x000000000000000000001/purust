#!/usr/bin/env node
// Three-layer CI benchmark & compile-time guardrail powered by polypurs.
//
// Layer 1 (deterministic, zero timing noise, blocking):
//   - Zero-purs compilation of polypurs full benchmark suite (AppWip, or legacy AppAll) in cold Release,
//     warm incremental no-op (mtime preservation), and --dev
//   - --profile-build JSON integrity: status === "completed", >= 200 emitted modules,
//     0 rewrite-limit warnings
//   - Emitted Rust code-size budget (total .rs bytes <= 1.25x baseline, max file <= 1.50x)
//   - General structural codegen sentinels on hot emitted modules
//   - 100% exact oracle validation across all suite benchmarks via polypurs/bin/benchmark/validate.py
//
// Layer 2 (compile-time ceilings, blocking):
//   - Cold Release purust compiler <= 60s, slowest single module <= 15s
//   - Warm incremental no-op <= 25s, --dev <= 45s
//   - Cargo release build <= 360s
//
// Layer 3 (noise-resistant runtime guardrails, blocking):
//   - Same-runner C11 -O3 normalization on the 40 macro benchmarks (macro40.c):
//     G(purust / C) <= 1.50x baseline + per-macro anti-explosion cap
//   - Calibrated Rust micro-loop across all suite benchmarks:
//     total <= 3.0x calibrated baseline + per-case anti-explosion cap (baseline >= 150 us)
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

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
    maxSingleModuleMs: 15000,
    maxCargoBuildMs: 360000,
    codeSizeTotalMultiplier: 1.25,
    codeSizeMaxFileMultiplier: 1.5,
    macroGeomeanMultiplier: 1.5,
    macroCaseMultiplier: 3.5,
    macroCaseMinCUs: 20,
    macroCaseMinDeltaUs: 2000,
    totalMultiplier: 3.0,
    caseMultiplier: 5.0,
    caseMinBaselineUs: 150,
    caseMinDeltaUs: 2500,
    abGeomeanFailRatio: 1.15,
    abTotalFailRatio: 1.2,
    abCaseFailRatio: 1.75,
    abCaseMinBaseUs: 150,
    abCaseMinDeltaUs: 1500,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--bin" || a === "--compiler") opts.bin = path.resolve(argv[++i]);
    else if (a === "--base-compiler") opts.baseCompiler = argv[++i] ? path.resolve(argv[i]) : null;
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
        "Usage: node tools/ci-benchmark-guard.mjs [--compiler|--bin <purust>] [--base-compiler <purust>] [--polypurs <dir> | --clone-polypurs <dir>] [--lib-root <dir>] [--markdown|--summary-file <md>] [--report|--json <file>] [--write-baseline] [--skip-dev-run] [--warn-only]",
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
  const parsed = JSON.parse(run.stdout.trim());
  return parsed;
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

export const evaluateAbComparison = (baseMap, candMap, opts = {}) => {
  const geomeanCap = opts.abGeomeanFailRatio ?? 1.15;
  const totalCap = opts.abTotalFailRatio ?? 1.2;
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
        `Layer 3 (same-runner A/B case): ${label} ${candUs.toFixed(1)} us vs base ${baseUs.toFixed(1)} us (${ratio.toFixed(2)}x > ${caseCap}x)`,
      );
    }
  }

  const geomeanRatio = Number(geoMean(ratios).toFixed(4));
  const totalRatio = baseTotalUs > 0 ? Number((candTotalUs / baseTotalUs).toFixed(4)) : 1;
  const failures = [];
  if (shared.length > 0 && geomeanRatio > geomeanCap) {
    failures.push(`Layer 3 (same-runner A/B): G(candidate/base) = ${geomeanRatio}x > cap ${geomeanCap}x`);
  }
  if (shared.length > 0 && totalRatio > totalCap) {
    failures.push(
      `Layer 3 (same-runner A/B): total ${(candTotalUs / 1000).toFixed(2)} ms vs base ${(baseTotalUs / 1000).toFixed(2)} ms (${totalRatio}x > ${totalCap}x)`,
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

function main() {
  const opts = parseArgs(process.argv.slice(2));
  const failures = [];
  const polypursDir = opts.clonePolypurs ? clonePinnedPolypurs(opts.clonePolypurs) : opts.polypurs;
  const { work, entryModule, isUnified, expectedCount } = prepareWorkspace(polypursDir, opts.libRoot);

  try {
    console.log(`[bench-guard] purust: ${opts.bin}`);
    if (opts.baseCompiler) console.log(`[bench-guard] base:   ${opts.baseCompiler}`);
    console.log(`[bench-guard] polypurs: ${polypursDir} (entry: ${entryModule}, ${expectedCount} cases)`);

    // 1. Cold Release compile with --profile-build
    const relOut = path.join(work, "out-release");
    const relRes = invokePurust(
      opts.bin,
      ["--spago", "--main", entryModule, "--out", relOut, "--force", "--profile-build"],
      work,
      180000,
    );
    if (relRes.status !== 0) {
      throw new Error(`Cold Release compile failed:\n${relRes.stderr}\n${relRes.stdout}`);
    }
    const relParsed = parseCompileOutput(relRes.stderr);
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

    const relCompileMs = Math.round(relProf?.total_ms ?? relRes.wallMs);
    const slowestMod = relProf?.slowest_modules?.[0] ?? { name: "?", ms: 0 };
    if (relCompileMs > opts.maxCompileReleaseMs) {
      failures.push(`Layer 2: cold Release compile ${relCompileMs} ms > ${opts.maxCompileReleaseMs} ms`);
    }
    if (slowestMod.ms > opts.maxSingleModuleMs) {
      failures.push(
        `Layer 2: slowest module ${slowestMod.name} took ${slowestMod.ms} ms > ${opts.maxSingleModuleMs} ms`,
      );
    }

    // 2. Warm incremental no-op run (mtime preservation + speed cap)
    const sampleFile = path.join(relOut, "src/main.rs");
    const mtimeBefore = fs.statSync(sampleFile).mtimeMs;
    const warmRes = invokePurust(
      opts.bin,
      ["--spago", "--main", entryModule, "--out", relOut, "--profile-build"],
      work,
      120000,
    );
    if (warmRes.status !== 0) {
      failures.push(`Layer 1: warm incremental compile failed: ${warmRes.stderr}`);
    } else {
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

    // 3. Optional --dev cold compile
    let devCompileMs = null;
    if (!opts.skipDevRun) {
      const devOut = path.join(work, "out-dev");
      const devRes = invokePurust(
        opts.bin,
        ["--dev", "--spago", "--main", entryModule, "--out", devOut, "--output", path.join(work, "out-dev-cache"), "--profile-build"],
        work,
        180000,
      );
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

    // 5. Cargo release build + run + exact oracle validation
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
    const runRes = runCmd(binPath, [], { cwd: work, timeout: 180000 });
    if (runRes.status !== 0) {
      throw new Error(`${entryModule} binary failed (exit ${runRes.status}):\n${runRes.stderr}`);
    }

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

    const rows = parseBenchmarks(runRes.stdout);
    if (rows.length !== expectedCount) {
      failures.push(`Layer 1: expected ${expectedCount} parsed benchmarks, got ${rows.length}`);
    }
    const benchMap = Object.fromEntries(rows.map((r) => [r.label, r.us]));
    const allTotalMs = rows.reduce((s, r) => s + r.us, 0) / 1000;

    // 6. Layer 3: Rust micro-loop calibration + C11 -O3 macro40 normalization + optional same-runner A/B
    const rustCal = calibrateRustRunner(work);
    const cMacro40 = runMacro40CReference(polypursDir, work);

    let abComparison = null;
    if (opts.baseCompiler && fs.existsSync(opts.baseCompiler)) {
      const baseOut = path.join(work, "out-base");
      const baseCache = path.join(work, "out-base-cache");
      const baseCompile = invokePurust(
        opts.baseCompiler,
        ["--spago", "--main", entryModule, "--out", baseOut, "--output", baseCache, "--force", "--profile-build"],
        work,
        180000,
      );
      if (baseCompile.status === 0) {
        const baseCargo = runCmd("cargo", ["build", "--release"], { cwd: baseOut, timeout: opts.maxCargoBuildMs + 60000 });
        if (baseCargo.status === 0) {
          const baseBin = path.join(baseOut, "target/release/purust_output");
          // Interleaved ABBA execution (cand run 1 already captured in benchMap).
          const baseRun1 = runCmd(baseBin, [], { cwd: work, timeout: 180000 });
          const baseRun2 = runCmd(baseBin, [], { cwd: work, timeout: 180000 });
          const candRun2 = runCmd(binPath, [], { cwd: work, timeout: 180000 });
          if (baseRun1.status === 0 && baseRun2.status === 0 && candRun2.status === 0) {
            const baseMerged = mergeBestOfRuns([
              Object.fromEntries(parseBenchmarks(baseRun1.stdout).map((r) => [r.label, r.us])),
              Object.fromEntries(parseBenchmarks(baseRun2.stdout).map((r) => [r.label, r.us])),
            ]);
            const candMerged = mergeBestOfRuns([
              benchMap,
              Object.fromEntries(parseBenchmarks(candRun2.stdout).map((r) => [r.label, r.us])),
            ]);
            const evalAb = evaluateAbComparison(baseMerged, candMerged, opts);
            const baseProf = parseCompileOutput(baseCompile.stderr).profile;
            abComparison = {
              ...evalAb,
              baseCompileReleaseMs: Math.round(baseProf?.total_ms ?? baseCompile.wallMs),
              candCompileReleaseMs: relCompileMs,
            };
            failures.push(...evalAb.failures);
          }
        }
      }
      fs.rmSync(baseOut, { recursive: true, force: true });
      fs.rmSync(baseCache, { recursive: true, force: true });
    }

    let macro40GeomeanVsC = null;
    const macro40Ratios = {};
    if (cMacro40) {
      const ratios = [];
      for (const [label, cInfo] of Object.entries(cMacro40)) {
        if (typeof benchMap[label] === "number" && cInfo.us > 0) {
          const ratio = benchMap[label] / cInfo.us;
          macro40Ratios[label] = Number(ratio.toFixed(4));
          ratios.push(ratio);
        }
      }
      macro40GeomeanVsC = Number(geoMean(ratios).toFixed(4));
    }

    if (opts.writeBaseline) {
      const baseline = {
        generated_at: new Date().toISOString().slice(0, 10),
        platform: `${os.platform()}-${os.arch()}`,
        modules: relProf?.modules ?? 0,
        expected_cases: expectedCount,
        code_size: codeSize,
        rust_cal_ms: rustCal.cal_ms,
        rust_cal_checksum: rustCal.checksum,
        all_total_ms: Number(allTotalMs.toFixed(3)),
        macro40_geomean_vs_c: macro40GeomeanVsC,
        macro40_ratios_vs_c: macro40Ratios,
        cases_us: Object.fromEntries(rows.map((r) => [r.label, Number(r.us.toFixed(3))])),
      };
      fs.writeFileSync(BASELINE_PATH, JSON.stringify(baseline, null, 2) + "\n", "utf8");
      console.log(`[bench-guard] Wrote baseline to ${BASELINE_PATH}`);
    }

    let scale = 1.0;
    let baseline = null;
    if (fs.existsSync(BASELINE_PATH)) {
      baseline = JSON.parse(fs.readFileSync(BASELINE_PATH, "utf8"));

      // Code size budget
      const maxTotalBytes = Math.round(baseline.code_size.totalBytes * opts.codeSizeTotalMultiplier);
      if (codeSize.totalBytes > maxTotalBytes) {
        failures.push(
          `Layer 1: emitted Rust total size ${codeSize.totalBytes} B > ${maxTotalBytes} B (${opts.codeSizeTotalMultiplier}x baseline)`,
        );
      }
      const maxSingleBytes = Math.round(baseline.code_size.maxFileBytes * opts.codeSizeMaxFileMultiplier);
      if (codeSize.maxFileBytes > maxSingleBytes) {
        failures.push(
          `Layer 1: largest Rust file ${codeSize.maxFile} is ${codeSize.maxFileBytes} B > ${maxSingleBytes} B (${opts.codeSizeMaxFileMultiplier}x baseline)`,
        );
      }

      // Layer 3A: C11 -O3 macro40 geomean & per-case ratio guard
      if (macro40GeomeanVsC !== null && baseline.macro40_geomean_vs_c) {
        const capGeo = Number((baseline.macro40_geomean_vs_c * opts.macroGeomeanMultiplier).toFixed(3));
        if (macro40GeomeanVsC > capGeo) {
          failures.push(
            `Layer 3 (C11 macro40): G(purust/C) = ${macro40GeomeanVsC}x > cap ${capGeo}x (baseline ${baseline.macro40_geomean_vs_c}x)`,
          );
        }
        for (const [label, cInfo] of Object.entries(cMacro40)) {
          const baseRatio = baseline.macro40_ratios_vs_c?.[label];
          const curUs = benchMap[label];
          if (!baseRatio || typeof curUs !== "number" || cInfo.us < opts.macroCaseMinCUs) continue;
          const curRatio = curUs / cInfo.us;
          const expectedUs = cInfo.us * baseRatio;
          if (curRatio > baseRatio * opts.macroCaseMultiplier && curUs - expectedUs > opts.macroCaseMinDeltaUs) {
            failures.push(
              `Layer 3 (C11 macro40 case): ${label} ratio ${curRatio.toFixed(2)}x/C vs baseline ${baseRatio.toFixed(2)}x/C (${curUs.toFixed(1)} us vs C ${cInfo.us.toFixed(1)} us)`,
            );
          }
        }
      }

      // Layer 3B: Calibrated runner scale (max of Rust micro-loop and C11 -O3 macro40 median)
      const rustScale = baseline.rust_cal_ms > 0 ? rustCal.cal_ms / baseline.rust_cal_ms : 1.0;
      const cMacroScale = computeMacro40RunnerScale(cMacro40, baseline);
      scale = Math.min(4.0, Math.max(1.0, rustScale, cMacroScale));
      const baseTotalMs = baseline.all_total_ms ?? baseline.all143_total_ms;
      const totalCapMs = baseTotalMs * scale * opts.totalMultiplier;
      if (allTotalMs > totalCapMs) {
        failures.push(
          `Layer 3 (${entryModule} ${expectedCount}): total ${allTotalMs.toFixed(2)} ms > cap ${totalCapMs.toFixed(2)} ms (baseline ${baseTotalMs} ms * scale ${scale.toFixed(2)} * ${opts.totalMultiplier})`,
        );
      }
      const baseCasesUs = Object.fromEntries(
        Object.entries(baseline.cases_us || {}).map(([k, v]) => [canonicalLabel(k), v]),
      );
      const missingBaseCases = rows.filter((r) => typeof baseCasesUs[r.label] !== "number").map((r) => r.label);
      if (baseline.cases_us && missingBaseCases.length > 0) {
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
            `Layer 3 (case explosion): ${r.label} took ${r.us.toFixed(1)} us vs calibrated baseline ${scaledBase.toFixed(1)} us (${(r.us / scaledBase).toFixed(2)}x)`,
          );
        }
      }
    }

    const report = {
      ok: failures.length === 0,
      modules: relProf?.modules ?? 0,
      compile_release_ms: relCompileMs,
      compile_warm_ms: warmCompileMs,
      compile_dev_ms: devCompileMs,
      slowest_module: slowestMod,
      cargo_build_release_ms: cargoBuildMs,
      code_size: codeSize,
      oracles_validated: rows.length,
      expected_cases: expectedCount,
      all_total_ms: Number(allTotalMs.toFixed(3)),
      macro40_geomean_vs_c: macro40GeomeanVsC,
      macro40_ratios_vs_c: macro40Ratios,
      cases_us: Object.fromEntries(rows.map((r) => [r.label, Number(r.us.toFixed(3))])),
      rust_cal_ms: rustCal.cal_ms,
      runner_scale: Number(scale.toFixed(3)),
      ab_comparison: abComparison,
      failures,
    };

    const baseTotalDisplay = baseline ? (baseline.all_total_ms ?? baseline.all143_total_ms) : null;
    const md = [
      `## purust CI Benchmark Guard (${report.ok ? "PASS" : "FAIL"})`,
      "",
      "| Metric | Measured | Cap / Baseline |",
      "| --- | ---: | ---: |",
      `| Modules compiled (\`${entryModule}\`) | ${report.modules} | >= 200 |`,
      `| Cold Release \`purust\` compile | ${report.compile_release_ms} ms | <= ${opts.maxCompileReleaseMs} ms |`,
      `| Slowest single module (\`${slowestMod.name}\`) | ${slowestMod.ms} ms | <= ${opts.maxSingleModuleMs} ms |`,
      `| Warm incremental no-op | ${report.compile_warm_ms} ms | <= ${opts.maxCompileWarmMs} ms (mtime preserved) |`,
      ...(devCompileMs !== null ? [`| Cold \`--dev\` compile | ${devCompileMs} ms | <= ${opts.maxCompileDevMs} ms |`] : []),
      `| \`cargo build --release\` | ${report.cargo_build_release_ms} ms | <= ${opts.maxCargoBuildMs} ms |`,
      `| Emitted Rust size | ${(codeSize.totalBytes / 1024).toFixed(1)} KiB (${codeSize.fileCount} files) | ${baseline ? `<= ${((baseline.code_size.totalBytes * opts.codeSizeTotalMultiplier) / 1024).toFixed(1)} KiB` : "baseline written"} |`,
      `| Exact oracle validation | ${rows.length}/${expectedCount} | ${expectedCount}/${expectedCount} |`,
      `| \`${entryModule}\` ${expectedCount} total runtime | ${allTotalMs.toFixed(2)} ms | ${baseline ? `baseline ${baseTotalDisplay} ms (scale ${scale.toFixed(2)}x)` : "baseline written"} |`,
      ...(macro40GeomeanVsC !== null
        ? [`| Macro-40 same-runner \`G(purust/C -O3)\` | ${macro40GeomeanVsC}x | ${baseline?.macro40_geomean_vs_c ? `baseline ${baseline.macro40_geomean_vs_c}x (cap ${(baseline.macro40_geomean_vs_c * opts.macroGeomeanMultiplier).toFixed(2)}x)` : "baseline written"} |`]
        : []),
      ...(abComparison
        ? [
            `| Same-runner A/B \`G(candidate/base)\` (${abComparison.casesCompared} cases) | ${abComparison.geomeanRatio}x | <= ${opts.abGeomeanFailRatio}x (base ${abComparison.baseTotalMs} ms -> cand ${abComparison.candTotalMs} ms) |`,
          ]
        : []),
      "",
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
  main();
}
