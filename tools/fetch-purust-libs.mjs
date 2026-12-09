#!/usr/bin/env node
// Fetch pinned purust-* FFI libraries declared in bootstrap-sources.json
// for CI benchmark guardrails and release smoke tests.
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));

function parseArg(name, fallback = "") {
  const idx = process.argv.indexOf(name);
  return idx >= 0 && idx + 1 < process.argv.length ? process.argv[idx + 1] : fallback;
}

const manifestPath = path.resolve(parseArg("--manifest", path.join(ROOT, "bootstrap-sources.json")));
const destDir = parseArg("--dest");
const onlyRaw = parseArg("--only", "");
if (!destDir) {
  console.error("Usage: node tools/fetch-purust-libs.mjs --dest <dir> [--manifest <file>] [--only pkg1,pkg2,...]");
  process.exit(1);
}

const manifest = JSON.parse(fs.readFileSync(manifestPath, "utf8"));
const resolvedDest = path.resolve(destDir);
fs.mkdirSync(resolvedDest, { recursive: true });

const onlySet = onlyRaw ? new Set(onlyRaw.split(",").map((s) => s.trim()).filter(Boolean)) : null;
const entries = Object.entries(manifest.libraries ?? {}).filter(([name]) => !onlySet || onlySet.has(name));

for (const [name, entry] of entries) {
  const targetDir = path.join(resolvedDest, `purust-${name}`);
  if (fs.existsSync(targetDir)) continue;
  fs.mkdirSync(targetDir, { recursive: true });
  execFileSync("git", ["init", "-q"], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["remote", "add", "origin", entry.url], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["fetch", "--depth", "1", "origin", entry.rev], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["checkout", "-q", "FETCH_HEAD"], { cwd: targetDir, stdio: "inherit" });
}

console.log(`Fetched ${entries.length} purust FFI libraries into ${resolvedDest}`);
