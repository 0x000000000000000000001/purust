#!/usr/bin/env node
// Fetch pinned gopurs support libraries declared in gopurs/bootstrap-sources.json
// for clean CI and release builds of `purust-native`.
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";

function parseArg(name, fallback = "") {
  const idx = process.argv.indexOf(name);
  return idx >= 0 && idx + 1 < process.argv.length ? process.argv[idx + 1] : fallback;
}

const manifestPath = parseArg("--manifest");
const destDir = parseArg("--dest");
if (!manifestPath || !destDir) {
  console.error("Usage: node tools/fetch-native-deps.mjs --manifest <bootstrap-sources.json> --dest <dir>");
  process.exit(1);
}

const manifest = JSON.parse(fs.readFileSync(path.resolve(manifestPath), "utf8"));
const resolvedDest = path.resolve(destDir);
fs.mkdirSync(resolvedDest, { recursive: true });

const entries = Object.entries(manifest.libraries ?? {});
for (const [name, entry] of entries) {
  const targetDir = path.join(resolvedDest, `gopurs-${name}`);
  if (fs.existsSync(targetDir)) continue;
  fs.mkdirSync(targetDir, { recursive: true });
  execFileSync("git", ["init", "-q"], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["remote", "add", "origin", entry.url], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["fetch", "--depth", "1", "origin", entry.rev], { cwd: targetDir, stdio: "inherit" });
  execFileSync("git", ["checkout", "-q", "FETCH_HEAD"], { cwd: targetDir, stdio: "inherit" });
}

console.log(`Fetched ${entries.length} gopurs support libraries into ${resolvedDest}`);
