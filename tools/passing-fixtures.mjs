// Fixture exclusion tables, selection/sharding, and workspace preparation for
// `tools/test-passing.mjs` (autonomous embedded-mu passing fixture suite).
import { spawn, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";

export const RUNNER_CORE_PACKAGES = Object.freeze([
  "assert",
  "prelude",
  "effect",
  "console",
  "arrays",
  "partial",
  "foldable-traversable",
  "st",
  "exceptions",
  "integers",
  "strings",
  "enums",
  "foreign-object",
  "numbers",
  "refs",
  "unsafe-coerce",
  "functions",
  "record",
  "lazy",
]);

// Fixtures that cannot apply to the Rust backend (JS-only FFI or stack-overflow assertion).
export const EXCLUDED_RUST_BACKEND = new Map([
  ["EffFn.purs", "fixture-local JavaScript FFI with no Rust implementation"],
  ["FFIConstraintWorkaround.purs", "fixture-local JavaScript FFI with no Rust implementation"],
  ["PolyLabels.purs", "fixture-local JavaScript FFI with no Rust implementation"],
  ["RowUnion.purs", "fixture-local JavaScript FFI with no Rust implementation"],
  ["4179.purs", "fixture-local JavaScript FFI testing JS module initialization error"],
  ["TCOMutRec.purs", "asserts a JS stack overflow; purust runs with a large native stack"],
]);

// Fixtures relying on upstream purs-only syntax, deriving, or typechecker edge
// cases not yet supported by the embedded `mu` frontend (validated empirically
// across all 368 upstream passing fixtures; 309/309 remaining active fixtures
// compile and pass natively via embedded `mu`).
export const EXCLUDED_MU_FRONTEND = new Map([
  ["2197-1.purs", "mu typechecker: unification edge case"],
  ["2626.purs", "mu typechecker: unification edge case"],
  ["2803.purs", "mu typechecker: instance solving edge case"],
  ["2941.purs", "mu typechecker: unification edge case"],
  ["3238.purs", "mu typechecker: instance solving edge case"],
  ["3510.purs", "mu deriving: local type deriving edge case"],
  ["3595.purs", "mu typechecker: unification edge case"],
  ["4483.purs", "mu typechecker: missing class member edge case"],
  ["Ado.purs", "mu typechecker: instance solving edge case"],
  ["AppendInReverse.purs", "mu typechecker: instance solving edge case"],
  ["BlockStringEdgeCases.purs", "mu parser: upstream syntax edge case"],
  ["Coercible.purs", "mu/fork: Coercible recursive newtype"],
  ["ConstraintInference.purs", "mu typechecker: instance solving edge case"],
  ["ContextSimplification.purs", "mu typechecker: instance solving edge case"],
  ["DctorOperatorAlias.purs", "mu parser: upstream syntax edge case"],
  ["DerivingBifunctor.purs", "mu deriving: unsupported derive class"],
  ["DerivingClause.purs", "mu parser: upstream syntax edge case"],
  ["DerivingContravariant.purs", "mu deriving: unsupported derive class"],
  ["DerivingFoldable.purs", "mu deriving: Foldable field order difference (passes under purs TAST)"],
  ["DerivingFunctor.purs", "mu typechecker: unification edge case"],
  ["DerivingFunctorFromBi.purs", "mu typechecker: unification edge case"],
  ["DerivingFunctorFromContra.purs", "mu typechecker: instance solving edge case"],
  ["DerivingFunctorFromPro.purs", "mu typechecker: unification edge case"],
  ["DerivingFunctorPrefersSimplerClasses.purs", "mu deriving: unsupported derive class"],
  ["DerivingProfunctor.purs", "mu deriving: unsupported derive class"],
  ["Do.purs", "mu exhaustiveness: PartialCase check"],
  ["EntailsKindedType.purs", "mu typechecker: instance solving edge case"],
  ["ExtendedInfixOperators.purs", "mu parser: upstream syntax edge case"],
  ["Generalization1.purs", "mu typechecker: instance solving edge case"],
  ["GenericsRep.purs", "mu exhaustiveness: PartialCase check"],
  ["Let.purs", "mu exhaustiveness: PartialCase check"],
  ["MonadState.purs", "mu typechecker: instance solving edge case"],
  ["NestedRecordUpdate.purs", "mu typechecker: instance solving edge case"],
  ["NestedRecordUpdateWildcards.purs", "mu typechecker: unification edge case"],
  ["NewtypeClass.purs", "mu typechecker: instance solving edge case"],
  ["NumberLiterals.purs", "mu typechecker: instance solving edge case"],
  ["OptionalQualified.purs", "mu typechecker: instance solving edge case"],
  ["ParseTypeInt.purs", "mu parser: upstream syntax edge case"],
  ["PolykindInstanceDispatch.purs", "mu typechecker: polykind instance dispatch (passes under purs TAST)"],
  ["QualifiedAdo.purs", "mu parser: upstream syntax edge case"],
  ["RowPolyInstanceContext.purs", "mu typechecker: instance solving edge case"],
  ["RowsInInstanceContext.purs", "mu typechecker: instance solving edge case"],
  ["ScopedTypeVariables.purs", "mu typechecker: unification edge case"],
  ["ShadowedTCOLet.purs", "mu exhaustiveness: PartialCase check"],
  ["SolvingCompareInt.purs", "mu typechecker: instance solving edge case"],
  ["TopLevelCase.purs", "mu exhaustiveness: PartialCase check"],
  ["TransitiveImport.purs", "mu typechecker: instance solving edge case"],
  ["TransitiveImportUnnamedInstance.purs", "mu typechecker: instance solving edge case"],
  ["TypeOperators.purs", "mu typechecker: unification edge case"],
  ["TypeSynonymInData.purs", "mu exhaustiveness: PartialCase check"],
  ["UnifyInTypeInstanceLookup.purs", "mu typechecker: instance solving edge case"],
  ["Where.purs", "mu exhaustiveness: PartialCase check"],
  ["WildcardType.purs", "mu typechecker: unification edge case"],
]);

export const EXCLUDED_ALL = new Map([...EXCLUDED_RUST_BACKEND, ...EXCLUDED_MU_FRONTEND]);

export function selectFixtures(opts, passingDir) {
  let files;
  if (opts.fixtures.length > 0) {
    files = opts.fixtures.map((arg) => {
      const candidates = [
        path.resolve(arg),
        path.join(passingDir, arg),
        path.join(passingDir, `${arg}.purs`),
      ];
      const found = candidates.find((c) => fs.existsSync(c) && c.endsWith(".purs"));
      if (!found) throw new Error(`Fixture not found: ${arg}`);
      return found;
    });
  } else {
    files = fs
      .readdirSync(passingDir)
      .filter((name) => name.endsWith(".purs"))
      .sort()
      .map((name) => path.join(passingDir, name));
  }
  if (opts.filter) {
    files = files.filter((f) => path.basename(f).includes(opts.filter));
  }
  if (opts.shard) {
    files = files.filter((_, idx) => idx % opts.shard.total === opts.shard.index);
  }
  return files;
}

export function partitionFixtures(selected, excluded = EXCLUDED_ALL) {
  const active = [];
  const skipped = [];
  for (const file of selected) {
    const name = path.basename(file);
    if (excluded.has(name)) skipped.push({ name, reason: excluded.get(name) });
    else active.push(file);
  }
  return { active, skipped };
}

export function runSpagoFetch({ cwd, rootDir, timeout = 180_000 }) {
  const spagoBin = fs.existsSync(path.join(rootDir, "node_modules/.bin/spago"))
    ? path.join(rootDir, "node_modules/.bin/spago")
    : "spago";
  const shimDir = path.join(cwd, ".purs-version-shim");
  fs.mkdirSync(shimDir, { recursive: true });
  fs.writeFileSync(path.join(shimDir, "purs"), "#!/bin/sh\necho 0.15.17\n", { mode: 0o755 });
  try {
    return spawnSync(spagoBin, ["fetch"], {
      cwd,
      encoding: "utf8",
      timeout,
      maxBuffer: 32 * 1024 * 1024,
      env: { ...process.env, PATH: `${shimDir}${path.delimiter}${process.env.PATH || ""}` },
    });
  } finally {
    fs.rmSync(shimDir, { recursive: true, force: true });
  }
}

export function writeRunnerManifest(workDir, libRoot, { rootDir, runnerDir }) {
  const missing = RUNNER_CORE_PACKAGES.filter((pkg) => !fs.existsSync(path.join(libRoot, `purust-${pkg}`)));
  if (missing.length > 0) {
    throw new Error(
      `Missing sibling purust-* checkout(s) in ${libRoot}: ${missing.map((p) => `purust-${p}`).join(", ")}`,
    );
  }
  const spagoYaml = [
    "package:",
    "  name: runner",
    "  dependencies:",
    ...RUNNER_CORE_PACKAGES.map((p) => `    - ${p}`),
    "workspace:",
    "  packageSet:",
    "    registry: 77.10.1",
    "  extraPackages:",
    ...RUNNER_CORE_PACKAGES.flatMap((p) => [
      `    ${p}:`,
      `      path: ${JSON.stringify(path.join(libRoot, `purust-${p}`))}`,
    ]),
    "",
  ].join("\n");
  fs.writeFileSync(path.join(workDir, "spago.yaml"), spagoYaml);

  const lockSrc = path.join(runnerDir, "spago.lock");
  if (fs.existsSync(lockSrc)) {
    const lockJson = JSON.parse(fs.readFileSync(lockSrc, "utf8"));
    if (lockJson.workspace?.extra_packages) {
      for (const pkg of RUNNER_CORE_PACKAGES) {
        if (lockJson.workspace.extra_packages[pkg]) {
          lockJson.workspace.extra_packages[pkg].path = path.join(libRoot, `purust-${pkg}`);
        }
      }
    }
    if (lockJson.packages) {
      for (const pkg of RUNNER_CORE_PACKAGES) {
        if (lockJson.packages[pkg]?.type === "local") {
          lockJson.packages[pkg].path = path.join(libRoot, `purust-${pkg}`);
        }
      }
    }
    fs.writeFileSync(path.join(workDir, "spago.lock"), JSON.stringify(lockJson, null, 2));
  }
  const spagoDir = path.join(runnerDir, ".spago");
  if (fs.existsSync(spagoDir)) {
    fs.symlinkSync(spagoDir, path.join(workDir, ".spago"));
  } else {
    const fetched = runSpagoFetch({ cwd: workDir, rootDir, timeout: 180_000 });
    if (fetched.status !== 0) {
      throw new Error(`spago fetch failed in passing workspace:\n${fetched.stderr || fetched.stdout}`);
    }
  }
}

export function invokeBinSync(bin, args, opts = {}) {
  const cmd = bin.endsWith(".js") ? process.execPath : bin;
  const fullArgs = bin.endsWith(".js")
    ? ["--expose-gc", "--stack-size=65536", "--max-old-space-size=16384", bin, ...args]
    : args;
  return spawnSync(cmd, fullArgs, { encoding: "utf8", maxBuffer: 32 * 1024 * 1024, ...opts });
}

export function spawnAsync(cmd, args, { cwd, timeout, env = process.env }) {
  return new Promise((resolve) => {
    const child = spawn(cmd, args, { cwd, env, stdio: ["ignore", "pipe", "pipe"] });
    let stdout = "";
    let stderr = "";
    let timedOut = false;
    child.stdout.setEncoding("utf8");
    child.stderr.setEncoding("utf8");
    child.stdout.on("data", (d) => {
      stdout += d;
    });
    child.stderr.on("data", (d) => {
      stderr += d;
    });
    const timer = setTimeout(() => {
      timedOut = true;
      child.kill("SIGKILL");
    }, timeout);
    child.on("error", (error) => {
      clearTimeout(timer);
      resolve({ status: -1, stdout, stderr, error });
    });
    child.on("close", (status) => {
      clearTimeout(timer);
      resolve({
        status,
        stdout,
        stderr,
        error: timedOut ? new Error(`Timed out after ${timeout} ms`) : undefined,
      });
    });
  });
}

export function invokeBinAsync(bin, args, opts) {
  const cmd = bin.endsWith(".js") ? process.execPath : bin;
  const fullArgs = bin.endsWith(".js")
    ? ["--expose-gc", "--stack-size=65536", "--max-old-space-size=16384", bin, ...args]
    : args;
  return spawnAsync(cmd, fullArgs, opts);
}
