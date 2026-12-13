#!/usr/bin/env node
// Fetch pinned purust-* FFI libraries declared in bootstrap-sources.json
// for CI workflows, benchmark guardrails, and release smoke tests.
import { execFile } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { promisify } from "node:util";
import { fileURLToPath } from "node:url";

const execFileAsync = promisify(execFile);
const ROOT = fileURLToPath(new URL("../", import.meta.url));

function parseArg(name, fallback = "") {
  const idx = process.argv.indexOf(name);
  return idx >= 0 && idx + 1 < process.argv.length ? process.argv[idx + 1] : fallback;
}

const manifestPath = path.resolve(parseArg("--manifest", path.join(ROOT, "bootstrap-sources.json")));
const destDir = parseArg("--dest");
const onlyRaw = parseArg("--only", "");
const fromSpago = parseArg("--from-spago", "");
const jobs = Math.max(1, Number.parseInt(parseArg("--jobs", "8"), 10) || 8);

if (!destDir) {
  console.error("Usage: node tools/fetch-purust-libs.mjs --dest <dir> [--manifest <file>] [--only pkg1,pkg2,...] [--from-spago spago.yaml] [--jobs 8]");
  process.exit(1);
}

const manifest = JSON.parse(fs.readFileSync(manifestPath, "utf8"));
const resolvedDest = path.resolve(destDir);
fs.mkdirSync(resolvedDest, { recursive: true });

let onlySet = onlyRaw ? new Set(onlyRaw.split(",").map((s) => s.trim()).filter(Boolean)) : null;
if (fromSpago) {
  const yaml = fs.readFileSync(path.resolve(fromSpago), "utf8");
  const found = new Set();
  for (const m of yaml.matchAll(/\.\.\/purust-([a-z0-9-]+)/g)) {
    found.add(m[1]);
  }
  onlySet = onlySet ? new Set([...onlySet, ...found]) : found;
}

const entries = Object.entries(manifest.libraries ?? {}).filter(([name]) => !onlySet || onlySet.has(name));

async function fetchOne([name, entry]) {
  const targetDir = path.join(resolvedDest, `purust-${name}`);
  if (fs.existsSync(targetDir)) return false;
  fs.mkdirSync(targetDir, { recursive: true });
  await execFileAsync("git", ["init", "-q"], { cwd: targetDir });
  await execFileAsync("git", ["remote", "add", "origin", entry.url], { cwd: targetDir });
  await execFileAsync("git", ["fetch", "--depth", "1", "origin", entry.rev], { cwd: targetDir });
  await execFileAsync("git", ["checkout", "-q", "FETCH_HEAD"], { cwd: targetDir });
  return true;
}

let nextIndex = 0;
let fetched = 0;

async function worker() {
  while (nextIndex < entries.length) {
    const idx = nextIndex++;
    if (await fetchOne(entries[idx])) fetched++;
  }
}

await Promise.all(Array.from({ length: Math.min(jobs, Math.max(1, entries.length)) }, () => worker()));
console.log(`Fetched ${fetched} purust FFI libraries (${entries.length} requested) into ${resolvedDest}`);
