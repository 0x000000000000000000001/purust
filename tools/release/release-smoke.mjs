#!/usr/bin/env node
// End-to-end release smoke test supporting both:
//   1. Packaged mode (--package purust-X.Y.Z.tgz [--native FILE] [--hosts javascript,native]):
//      Installs ONLY the tarball offline with an empty npm cache and --ignore-scripts,
//      verifies package isolation, and exercises both JS and native hosts end-to-end.
//   2. Direct binary mode (--bin FILE):
//      Directly tests a standalone native binary or bin/purust.js.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import {
  chmodSync,
  copyFileSync,
  cpSync,
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { delimiter, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../../", import.meta.url));
const pkg = JSON.parse(readFileSync(join(ROOT, "package.json"), "utf8"));

function parseArgs(argv) {
  const opts = {
    bin: null,
    pkgArchive: null,
    native: null,
    hosts: ["javascript", "native"],
    libRoot: resolve(ROOT, ".."),
    requireExamples: false,
    report: null,
    keep: false,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--bin") opts.bin = resolve(argv[++i]);
    else if (a === "--package") opts.pkgArchive = resolve(argv[++i]);
    else if (a === "--native") opts.native = resolve(argv[++i]);
    else if (a === "--hosts") opts.hosts = argv[++i].split(",").map((s) => s.trim()).filter(Boolean);
    else if (a === "--lib-root") opts.libRoot = resolve(argv[++i]);
    else if (a === "--require-examples") opts.requireExamples = true;
    else if (a === "--report") opts.report = resolve(argv[++i]);
    else if (a === "--keep-workspace") opts.keep = true;
    else if (a === "-h" || a === "--help") opts.help = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  return opts;
}

function run(cmd, args, cwd, env = process.env, timeout = 240_000) {
  const res = spawnSync(cmd, args, {
    cwd,
    env,
    encoding: "utf8",
    maxBuffer: 32 * 1024 * 1024,
    timeout,
  });
  if (res.error) throw res.error;
  if (res.status !== 0) {
    throw new Error(
      `Command failed (exit ${res.status}): ${cmd} ${args.join(" ")}\n--- stdout ---\n${res.stdout}\n--- stderr ---\n${res.stderr}`,
    );
  }
  return res;
}

function invokeDriver(driver, args, cwd, env) {
  if (driver.endsWith(".js")) {
    return run(process.execPath, ["--expose-gc", "--stack-size=65536", "--max-old-space-size=16384", driver, ...args], cwd, env);
  }
  return run(driver, args, cwd, env);
}

function rewriteExampleSpago(exampleDir, libRoot) {
  const spagoPath = join(exampleDir, "spago.yaml");
  if (!existsSync(spagoPath)) return;
  const src = readFileSync(spagoPath, "utf8");
  writeFileSync(spagoPath, src.replaceAll("path: ../../../", `path: ${libRoot}/`), "utf8");
}

function exerciseIdiomaticFfiApp(driver, hostDir, env) {
  const appDir = join(hostDir, "idiomatic-probe");
  mkdirSync(join(appDir, "src"), { recursive: true });
  writeFileSync(
    join(appDir, "spago.yaml"),
    "package:\n  name: idiomatic-probe\n  dependencies: []\nworkspace: {}\n",
  );
  // Keep this probe completely self-contained with zero sibling packages.
  writeFileSync(
    join(appDir, "src/Main.purs"),
    `module Main where

foreign import data Effect :: Type -> Type
foreign import data Unit :: Type

foreign import greet :: String -> String
foreign import addInts :: Int -> Int -> Int
foreign import runProbe :: String -> Int -> Effect Unit

main :: Effect Unit
main = runProbe (greet "smoke") (addInts 40 2)
`,
  );
  writeFileSync(
    join(appDir, "src/Main.rs"),
    `pub fn greet(name: &str) -> String {
    format!("purust release {name}")
}

pub fn addInts(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn runProbe(label: &str, n: i64) {
    println!("{label}: {n}");
}
`,
  );

  invokeDriver(driver, ["--dev", "--main", "Main", "-o", "probe-app"], appDir, env);
  const out = run(join(appDir, "probe-app"), [], appDir, env);
  assert.equal(out.stdout.trim(), "purust release smoke: 42");

  // Verify invalid arity produces a clear compile-time diagnostic.
  writeFileSync(
    join(appDir, "src/Main.rs"),
    `pub fn greet(name: &str, extra: i32) -> String { format!("{name}:{extra}") }
pub fn addInts(a: i32, b: i32) -> i32 { a + b }
pub fn runProbe(label: &str, n: i64) { println!("{label}: {n}"); }
`,
  );
  const bad = spawnSync(
    driver.endsWith(".js") ? process.execPath : driver,
    driver.endsWith(".js")
      ? ["--stack-size=65536", driver, "--dev", "--main", "Main", "-o", "probe-bad"]
      : ["--dev", "--main", "Main", "-o", "probe-bad"],
    { cwd: appDir, env, encoding: "utf8", timeout: 180_000 },
  );
  assert.notEqual(bad.status, 0, "Invalid FFI arity must fail compilation");
  assert.match(bad.stdout + bad.stderr, /greet|parameter|arity|compile_error/i);
}

function smokeHost({ label, driver, expectedVersion, hostDir, env, libRoot, requireExamples }) {
  mkdirSync(hostDir, { recursive: true });
  const stages = [];

  // 1. --version & --help
  const ver = invokeDriver(driver, ["--version"], hostDir, env);
  assert.equal(ver.stdout.trim(), `purust ${expectedVersion}`, `${label}: unexpected --version: ${ver.stdout}`);
  const help = invokeDriver(driver, ["--help"], hostDir, env);
  assert.ok(help.stdout.includes("purust init"), `${label}: --help missing init`);
  stages.push("cli-metadata");

  // 2. purust init -> --dev, warm mtime preservation, and --threaded
  const initDir = join(hostDir, "starter");
  invokeDriver(driver, ["init", initDir], hostDir, env);
  const starterRs = readFileSync(join(initDir, "src/Main.rs"), "utf8");
  assert.ok(!starterRs.includes("Main_printReport"), "purust init should emit idiomatic FFI");
  invokeDriver(driver, ["--dev", "--main", "Main", "-o", "starter-dev"], initDir, env);
  const devOut = run(join(initDir, "starter-dev"), [], initDir, env);
  assert.ok(devOut.stdout.includes("fib(10) = 55"), `unexpected starter-dev stdout: ${devOut.stdout}`);
  const mainRs = join(initDir, "output/purust_output/src/main.rs");
  const mtimeBefore = statSync(mainRs).mtimeMs;
  invokeDriver(driver, ["--dev", "--main", "Main", "-q"], initDir, env);
  assert.equal(statSync(mainRs).mtimeMs, mtimeBefore, `${label}: warm rebuild modified unchanged main.rs mtime`);
  invokeDriver(driver, ["--threaded", "--dev", "--main", "Main", "-o", "starter-threaded"], initDir, env);
  const thrOut = run(join(initDir, "starter-threaded"), [], initDir, env);
  assert.ok(thrOut.stdout.includes("fib(10) = 55"), `unexpected starter-threaded stdout: ${thrOut.stdout}`);
  stages.push("init-dev-warm-threaded");

  // 3. Idiomatic FFI + compile-time arity diagnostic check
  exerciseIdiomaticFfiApp(driver, hostDir, env);
  stages.push("idiomatic-ffi-and-diagnostics");

  // 4. Runnable examples (hello-world + hello-ffi) when sibling purust-* libs exist
  if (existsSync(join(libRoot, "purust-prelude"))) {
    const hwDir = join(hostDir, "hello-world");
    cpSync(join(ROOT, "examples/hello-world"), hwDir, { recursive: true });
    rewriteExampleSpago(hwDir, libRoot);
    invokeDriver(driver, ["--dev", "--main", "Main", "-o", "hello-world"], hwDir, env);
    const hwOut = run(join(hwDir, "hello-world"), [], hwDir, env);
    assert.ok(hwOut.stdout.includes("Hello from purust"), `unexpected hello-world stdout: ${hwOut.stdout}`);

    const ffiDir = join(hostDir, "hello-ffi");
    cpSync(join(ROOT, "examples/hello-ffi"), ffiDir, { recursive: true });
    rewriteExampleSpago(ffiDir, libRoot);
    invokeDriver(driver, ["--dev", "--main", "Main", "-o", "hello-ffi"], ffiDir, env);
    const ffiOut = run(join(ffiDir, "hello-ffi"), [], ffiDir, env);
    assert.ok(ffiOut.stdout.includes("Hello from purust"), `unexpected hello-ffi stdout: ${ffiOut.stdout}`);
    stages.push("examples");
  } else if (requireExamples) {
    throw new Error(`--require-examples set, but ${join(libRoot, "purust-prelude")} was not found`);
  }

  console.log(`  [PASS] ${label}: ${stages.join(", ")}`);
  return { host: label, stages, passed: true };
}

function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (opts.help) {
    console.log(
      "Usage: node tools/release/release-smoke.mjs [--package FILE.tgz --native FILE --hosts javascript,native] [--bin FILE] [--lib-root DIR] [--require-examples] [--report FILE] [--keep-workspace]",
    );
    return;
  }

  const work = mkdtempSync(join(tmpdir(), "purust-release-smoke-"));
  let passed = false;
  try {
    const cleanEnv = { ...process.env, CARGO_INCREMENTAL: "0" };
    for (const key of Object.keys(cleanEnv)) {
      if (/^(PURUST_|NODE_PATH$|NODE_OPTIONS$)/.test(key)) delete cleanEnv[key];
    }
    const results = [];
    let version = pkg.version;
    let packageSHA256 = null;

    if (opts.pkgArchive) {
      if (opts.hosts.some((h) => !["javascript", "native"].includes(h))) {
        throw new Error("--hosts accepts javascript,native");
      }
      if (opts.hosts.includes("native") && !opts.native) {
        throw new Error("--hosts includes native, so --native FILE is required");
      }
      packageSHA256 = createHash("sha256").update(readFileSync(opts.pkgArchive)).digest("hex");
      const consumerDir = join(work, "consumer");
      mkdirSync(consumerDir, { recursive: true });
      writeFileSync(
        join(consumerDir, "package.json"),
        JSON.stringify({ name: "purust-release-smoke", version: "1.0.0", private: true }),
      );
      const npmEnv = { ...cleanEnv, npm_config_cache: join(work, "npm-cache") };
      run("npm", ["install", "--offline", "--ignore-scripts", "--no-audit", "--no-fund", opts.pkgArchive], consumerDir, npmEnv);

      const installed = join(consumerDir, "node_modules/purust");
      const installedPkg = JSON.parse(readFileSync(join(installed, "package.json"), "utf8"));
      version = installedPkg.version;
      for (const forbidden of ["src", "runtime", "output", "tests", "node_modules"]) {
        assert.equal(existsSync(join(installed, forbidden)), false, `tarball unexpectedly contains ${forbidden}`);
      }
      if (opts.hosts.includes("native")) {
        const destNative = join(installed, "bin/purust-native");
        copyFileSync(opts.native, destNative);
        chmodSync(destNative, 0o755);
      }

      const launcher = join(consumerDir, "node_modules/.bin/purust");
      const baseEnv = { ...cleanEnv, PATH: `${join(consumerDir, "node_modules/.bin")}${delimiter}${cleanEnv.PATH ?? ""}` };
      for (const host of opts.hosts) {
        const hostEnv = { ...baseEnv, PURUST_JS: host === "javascript" ? "1" : "0" };
        results.push(
          smokeHost({
            label: host,
            driver: launcher,
            expectedVersion: version,
            hostDir: join(work, `host-${host}`),
            env: hostEnv,
            libRoot: opts.libRoot,
            requireExamples: opts.requireExamples,
          }),
        );
      }
    } else {
      const bin =
        opts.bin ??
        (existsSync(join(ROOT, "bin/purust-native")) ? join(ROOT, "bin/purust-native") : join(ROOT, "bin/purust.js"));
      console.log(`Smoke-testing purust binary: ${bin}`);
      results.push(
        smokeHost({
          label: bin.endsWith(".js") ? "javascript" : "native",
          driver: bin,
          expectedVersion: version,
          hostDir: join(work, "direct"),
          env: cleanEnv,
          libRoot: opts.libRoot,
          requireExamples: opts.requireExamples,
        }),
      );
    }

    if (opts.report) {
      mkdirSync(join(opts.report, ".."), { recursive: true });
      writeFileSync(
        opts.report,
        JSON.stringify(
          {
            schema: 1,
            version,
            mode: opts.pkgArchive ? "packaged-offline" : "direct-binary",
            packageSHA256,
            node: process.version,
            rustc: run("rustc", ["--version"], work, cleanEnv).stdout.trim(),
            cargo: run("cargo", ["--version"], work, cleanEnv).stdout.trim(),
            tests: results,
          },
          null,
          2,
        ) + "\n",
      );
    }
    console.log("PASS: all purust release smoke tests succeeded.");
    passed = true;
  } finally {
    if (passed && !opts.keep) rmSync(work, { recursive: true, force: true });
    else if (!passed) console.error(`Workspace retained for inspection: ${work}`);
  }
}

main();
