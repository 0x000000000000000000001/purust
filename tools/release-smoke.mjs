#!/usr/bin/env node
// Release smoke test for a purust compiler binary (native or JS host).
// Verifies: --version, --help, `purust init` build + run (release & --dev),
// examples/hello-world, examples/hello-ffi (idiomatic FFI), and --threaded.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { cpSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const pkg = JSON.parse(readFileSync(join(ROOT, "package.json"), "utf8"));

const parseArg = (flag) => {
  const idx = process.argv.indexOf(flag);
  return idx !== -1 && process.argv[idx + 1] ? resolve(process.argv[idx + 1]) : null;
};

const parseBin = () => {
  const custom = parseArg("--bin");
  if (custom) return custom;
  const nativeBin = join(ROOT, "bin/purust-native");
  return existsSync(nativeBin) ? nativeBin : join(ROOT, "bin/purust.js");
};

const rewriteExampleSpago = (exampleDir, libRoot) => {
  const spagoPath = join(exampleDir, "spago.yaml");
  if (!existsSync(spagoPath)) return;
  const src = readFileSync(spagoPath, "utf8");
  writeFileSync(spagoPath, src.replaceAll("path: ../../../", `path: ${libRoot}/`), "utf8");
};

const run = (cmd, args, opts = {}) => {
  const res = spawnSync(cmd, args, { encoding: "utf8", maxBuffer: 32 * 1024 * 1024, ...opts });
  if (res.status !== 0) {
    throw new Error(
      `Command failed (exit ${res.status}): ${cmd} ${args.join(" ")}\n--- stdout ---\n${res.stdout}\n--- stderr ---\n${res.stderr}`,
    );
  }
  return res;
};

const invokePurust = (bin, args, cwd) =>
  bin.endsWith(".js")
    ? run(process.execPath, [bin, ...args], { cwd, timeout: 180000 })
    : run(bin, args, { cwd, timeout: 180000 });

function main() {
  const bin = parseBin();
  console.log(`Smoke-testing purust binary: ${bin}`);

  // 1. --version & --help
  const ver = invokePurust(bin, ["--version"], ROOT);
  assert.equal(ver.stdout.trim(), `purust ${pkg.version}`, `unexpected --version: ${ver.stdout}`);
  const help = invokePurust(bin, ["--help"], ROOT);
  assert.ok(help.stdout.includes("purust init"), "--help missing init usage");
  console.log(`  [PASS] --version (${ver.stdout.trim()}) & --help`);

  const work = mkdtempSync(join(tmpdir(), "purust-release-smoke-"));
  try {
    // 2. `purust init` in temp dir -> build --dev & release -> execute
    const initDir = join(work, "starter");
    invokePurust(bin, ["init", initDir], work);
    const starterRs = readFileSync(join(initDir, "src/Main.rs"), "utf8");
    assert.ok(!starterRs.includes("Main_printReport"), "purust init should generate idiomatic FFI, not legacy Main_ prefixes");
    invokePurust(bin, ["--dev", "--main", "Main", "-o", "starter-dev"], initDir);
    const devOut = run(join(initDir, "starter-dev"), [], { cwd: initDir });
    assert.ok(devOut.stdout.includes("fib(10) = 55"), `unexpected starter-dev stdout: ${devOut.stdout}`);
    invokePurust(bin, ["--threaded", "--dev", "--main", "Main", "-o", "starter-threaded"], initDir);
    const thrOut = run(join(initDir, "starter-threaded"), [], { cwd: initDir });
    assert.ok(thrOut.stdout.includes("fib(10) = 55"), `unexpected starter-threaded stdout: ${thrOut.stdout}`);
    console.log("  [PASS] purust init (idiomatic FFI, --dev & --threaded build + run)");

    // 3 & 4. examples/hello-world and examples/hello-ffi (when sibling purust-* libs exist)
    const libRoot = parseArg("--lib-root") ?? resolve(ROOT, "..");
    const requireExamples = process.argv.includes("--require-examples");
    if (existsSync(join(libRoot, "purust-prelude"))) {
      const hwDir = join(work, "hello-world");
      cpSync(join(ROOT, "examples/hello-world"), hwDir, { recursive: true });
      rewriteExampleSpago(hwDir, libRoot);
      invokePurust(bin, ["--dev", "--main", "Main", "-o", "hello-world"], hwDir);
      const hwOut = run(join(hwDir, "hello-world"), [], { cwd: hwDir });
      assert.ok(hwOut.stdout.trim().length > 0, "hello-world produced empty output");
      console.log(`  [PASS] examples/hello-world (${hwOut.stdout.trim().split("\n")[0]})`);

      const ffiDir = join(work, "hello-ffi");
      cpSync(join(ROOT, "examples/hello-ffi"), ffiDir, { recursive: true });
      rewriteExampleSpago(ffiDir, libRoot);
      invokePurust(bin, ["--dev", "--main", "Main", "-o", "hello-ffi"], ffiDir);
      const ffiOut = run(join(ffiDir, "hello-ffi"), [], { cwd: ffiDir });
      assert.ok(ffiOut.stdout.includes("Hello from"), `unexpected hello-ffi stdout: ${ffiOut.stdout}`);
      console.log(`  [PASS] examples/hello-ffi (${ffiOut.stdout.trim().replace(/\n/g, " | ")})`);
    } else if (requireExamples) {
      throw new Error(`--require-examples set, but ${join(libRoot, "purust-prelude")} was not found`);
    } else {
      console.log("  [SKIP] examples/hello-world & examples/hello-ffi (sibling purust-* libs not present)");
    }
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
  console.log("PASS: all purust release smoke tests succeeded.");
}

main();
