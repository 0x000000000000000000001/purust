#!/usr/bin/env node
// Verify byte-for-byte identical Rust emission between the JS host (bin/purust.js)
// and the native host (bin/purust-native), plus incremental mtime preservation.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { cpSync, existsSync, mkdtempSync, readFileSync, readdirSync, rmSync, statSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../../", import.meta.url));

function parseArgs(argv) {
  const opts = {
    js: join(ROOT, "bin/purust.js"),
    native: join(ROOT, "bin/purust-native"),
    libRoot: resolve(ROOT, ".."),
    requireExamples: false,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--js") opts.js = resolve(argv[++i]);
    else if (a === "--native") opts.native = resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = resolve(argv[++i]);
    else if (a === "--require-examples") opts.requireExamples = true;
    else if (a === "-h" || a === "--help") opts.help = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  return opts;
}

export function collectGeneratedHashes(dir, prefix = "") {
  const out = {};
  for (const entry of readdirSync(dir, { withFileTypes: true }).sort((a, b) => a.name.localeCompare(b.name))) {
    if (entry.name === "target" || entry.name === "Cargo.lock") continue;
    const rel = prefix ? `${prefix}/${entry.name}` : entry.name;
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      Object.assign(out, collectGeneratedHashes(full, rel));
    } else if (entry.name.endsWith(".rs") || entry.name === "Cargo.toml") {
      out[rel] = createHash("sha256").update(readFileSync(full)).digest("hex");
    }
  }
  return out;
}

function invoke(bin, args, cwd) {
  const cmd = bin.endsWith(".js") ? process.execPath : bin;
  const fullArgs = bin.endsWith(".js")
    ? ["--expose-gc", "--stack-size=65536", "--max-old-space-size=16384", bin, ...args]
    : args;
  const res = spawnSync(cmd, fullArgs, {
    cwd,
    encoding: "utf8",
    timeout: 180_000,
    maxBuffer: 32 * 1024 * 1024,
  });
  if (res.error) throw res.error;
  assert.equal(res.status, 0, `${bin} ${args.join(" ")} failed:\n${res.stdout}\n${res.stderr}`);
  return res;
}

function compareProject(label, projDir, extraFlags, opts) {
  const jsOut = join(projDir, ".identity-js");
  const natOut = join(projDir, ".identity-native");
  const jsCache = join(projDir, ".cache-js");
  const natCache = join(projDir, ".cache-native");
  invoke(opts.js, ["--main", "Main", "--output", jsCache, "--out", jsOut, ...extraFlags], projDir);
  invoke(opts.native, ["--main", "Main", "--output", natCache, "--out", natOut, ...extraFlags], projDir);
  const jsHashes = collectGeneratedHashes(jsOut);
  const natHashes = collectGeneratedHashes(natOut);
  const keys = Object.keys(jsHashes);
  assert.ok(keys.length > 0, `${label}: no generated files`);
  assert.deepEqual(jsHashes, natHashes, `${label}: JS and native hosts emitted different Rust files`);

  // Verify warm no-op preserves mtime on unchanged src/main.rs.
  const mainRs = join(natOut, "src/main.rs");
  const before = statSync(mainRs).mtimeMs;
  invoke(opts.native, ["--main", "Main", "--output", natCache, "--out", natOut, ...extraFlags], projDir);
  const after = statSync(mainRs).mtimeMs;
  assert.equal(after, before, `${label}: warm rebuild modified unchanged src/main.rs mtime`);

  rmSync(jsOut, { recursive: true, force: true });
  rmSync(natOut, { recursive: true, force: true });
  rmSync(jsCache, { recursive: true, force: true });
  rmSync(natCache, { recursive: true, force: true });
  console.log(`  [PASS] ${label}: ${keys.length} identical generated files + warm mtime preserved`);
  return keys.length;
}

function rewriteExampleSpago(exampleDir, libRoot) {
  const spagoPath = join(exampleDir, "spago.yaml");
  if (!existsSync(spagoPath)) return;
  const src = readFileSync(spagoPath, "utf8");
  writeFileSync(spagoPath, src.replaceAll("path: ../../../", `path: ${libRoot}/`), "utf8");
}

function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (opts.help) {
    console.log("Usage: node tools/checks/check-output-identity.mjs [--js <bin/purust.js>] [--native <bin/purust-native>] [--lib-root <dir>] [--require-examples]");
    return;
  }
  assert.ok(existsSync(opts.js), `JS host not found: ${opts.js}`);
  assert.ok(existsSync(opts.native), `Native host not found: ${opts.native}`);

  const work = mkdtempSync(join(tmpdir(), "purust-identity-"));
  try {
    console.log(`Checking JS vs native output identity:\n  js:     ${opts.js}\n  native: ${opts.native}`);
    const initDir = join(work, "starter");
    invoke(opts.native, ["init", initDir], work);
    compareProject("starter (release)", initDir, ["--release"], opts);
    compareProject("starter (--dev)", initDir, ["--dev"], opts);
    compareProject("starter (--threaded)", initDir, ["--threaded"], opts);

    if (existsSync(join(opts.libRoot, "purust-prelude"))) {
      for (const name of ["hello-world", "hello-ffi"]) {
        const dir = join(work, name);
        cpSync(join(ROOT, "examples", name), dir, { recursive: true });
        rewriteExampleSpago(dir, opts.libRoot);
        compareProject(`examples/${name} (release)`, dir, ["--release"], opts);
        compareProject(`examples/${name} (--dev)`, dir, ["--dev"], opts);
      }
    } else if (opts.requireExamples) {
      throw new Error(`--require-examples set, but ${join(opts.libRoot, "purust-prelude")} was not found`);
    } else {
      console.log("  [SKIP] examples/* (sibling purust-* libs not present)");
    }
    console.log("PASS: JS and native compiler hosts emit byte-for-byte identical Rust.");
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main();
}
