#!/usr/bin/env node
// Fetch and verify pinned compiler dependencies and purust-* libraries from
// bootstrap-sources.json for reproducible CI and release builds.
import { execFile, execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { promisify } from "node:util";
import { fileURLToPath } from "node:url";

const execFileAsync = promisify(execFile);
const ROOT = fileURLToPath(new URL("../../", import.meta.url));

export const CORE_PACKAGES = Object.freeze([
  "prelude",
  "effect",
  "console",
  "arrays",
  "strings",
  "integers",
  "numbers",
  "enums",
  "exceptions",
  "foldable-traversable",
  "foreign",
  "foreign-object",
  "functions",
  "lazy",
  "nullable",
  "ordered-collections",
  "partial",
  "record",
  "refs",
  "st",
  "unfoldable",
  "unsafe-coerce",
  "assert",
  "aff",
  "avar",
  "now",
  "datetime",
  "js-bigints",
  "js-date",
  "js-promise",
  "js-promise-aff",
  "yoga-json",
  "argonaut-core",
  "argonaut-codecs",
  "random",
  "uuid",
  "variant",
  "exists",
  "free",
  "run",
  "catenable-lists",
  "strings-extra",
  "quickcheck",
]);

function usage() {
  console.log(`Usage: node tools/ci/fetch-bootstrap.mjs [options]

Options:
  --manifest <path>       Path to bootstrap-sources.json (default: repo root)
  --workspace-root <dir>  Parent workspace for mu, pbo, purescript (default: ../..)
  --lib-root <dir>        Directory for purust-* libraries (default: ..)
  --deps                  Fetch pinned mu and purescript-backend-optimizer
  --with-purescript       Also fetch pinned purescript repo (for passing fixtures)
  --polypurs <dir>          Fetch pinned polypurs into <dir>
  --libs <spec>           Fetch purust-* libraries: all | core | comma-separated list
  --verify-libs <dir>     Verify installed purust-* git revisions match manifest
  --jobs <n>              Parallel git clone concurrency (default: 8)
  -h, --help              Show this help`);
}

function parseArgs(argv) {
  const opts = {
    manifest: path.join(ROOT, "bootstrap-sources.json"),
    workspaceRoot: path.resolve(ROOT, "../.."),
    libRoot: path.resolve(ROOT, ".."),
    deps: false,
    withPurescript: false,
    polypursDir: null,
    libs: null,
    verifyLibs: null,
    jobs: 8,
    help: false,
  };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--manifest") opts.manifest = path.resolve(argv[++i]);
    else if (a === "--workspace-root") opts.workspaceRoot = path.resolve(argv[++i]);
    else if (a === "--lib-root") opts.libRoot = path.resolve(argv[++i]);
    else if (a === "--deps") opts.deps = true;
    else if (a === "--with-purescript") opts.withPurescript = true;
    else if (a === "--polypurs") opts.polypursDir = path.resolve(argv[++i]);
    else if (a === "--libs") opts.libs = argv[++i];
    else if (a === "--verify-libs") opts.verifyLibs = path.resolve(argv[++i]);
    else if (a === "--jobs") opts.jobs = Math.max(1, Number.parseInt(argv[++i], 10) || 8);
    else if (a === "-h" || a === "--help") opts.help = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  return opts;
}

async function fetchRepo(targetDir, { url, rev }) {
  if (!url || !/^[a-f0-9]{40}$/.test(rev ?? "")) {
    throw new Error(`Invalid repository pin for ${targetDir}: ${JSON.stringify({ url, rev })}`);
  }
  if (fs.existsSync(path.join(targetDir, ".git"))) {
    const { stdout } = await execFileAsync("git", ["-C", targetDir, "rev-parse", "HEAD"]);
    if (stdout.trim() === rev) return false;
    await execFileAsync("git", ["-C", targetDir, "fetch", "--depth", "1", "origin", rev]);
    await execFileAsync("git", ["-C", targetDir, "checkout", "-q", "FETCH_HEAD"]);
    return true;
  }
  fs.mkdirSync(targetDir, { recursive: true });
  await execFileAsync("git", ["init", "-q"], { cwd: targetDir });
  await execFileAsync("git", ["remote", "add", "origin", url], { cwd: targetDir });
  await execFileAsync("git", ["fetch", "--depth", "1", "origin", rev], { cwd: targetDir });
  await execFileAsync("git", ["checkout", "-q", "FETCH_HEAD"], { cwd: targetDir });
  const { stdout } = await execFileAsync("git", ["-C", targetDir, "rev-parse", "HEAD"]);
  if (stdout.trim() !== rev) {
    throw new Error(`Fetched ${targetDir} at ${stdout.trim()}, expected ${rev}`);
  }
  return true;
}

function ensureSymlink(targetName, linkPath) {
  try {
    const st = fs.lstatSync(linkPath);
    if (st.isSymbolicLink() || st.isFile()) fs.rmSync(linkPath, { force: true });
    else return;
  } catch {
    // Does not exist yet.
  }
  fs.symlinkSync(targetName, linkPath);
}

export function verifyLibraryPins(manifest, libRoot, names = null) {
  const expected = manifest.libraries ?? {};
  const list = names ?? Object.keys(expected).sort();
  const errors = [];
  for (const name of list) {
    const pin = expected[name];
    if (!pin) {
      errors.push(`Unknown library not in bootstrap-sources.json: ${name}`);
      continue;
    }
    const dir = path.join(libRoot, `purust-${name}`);
    if (!fs.existsSync(dir)) {
      errors.push(`Missing purust-${name} in ${libRoot}`);
      continue;
    }
    const head = execFileSync("git", ["-C", dir, "rev-parse", "HEAD"], { encoding: "utf8" }).trim();
    if (head !== pin.rev) {
      errors.push(`purust-${name}: HEAD ${head} != pinned ${pin.rev}`);
    }
    const dirty = execFileSync("git", ["-C", dir, "status", "--porcelain", "--untracked-files=no"], {
      encoding: "utf8",
    }).trim();
    if (dirty) {
      errors.push(`purust-${name}: tracked working tree changes detected`);
    }
  }
  if (errors.length > 0) {
    throw new Error(`Library pin verification failed:\n${errors.map((e) => `  - ${e}`).join("\n")}`);
  }
  return list.length;
}

async function runPool(items, concurrency, fn) {
  let cursor = 0;
  let changed = 0;
  const worker = async () => {
    while (cursor < items.length) {
      const idx = cursor++;
      if (await fn(items[idx])) changed += 1;
    }
  };
  await Promise.all(Array.from({ length: Math.min(concurrency, Math.max(1, items.length)) }, () => worker()));
  return changed;
}

async function main() {
  const opts = parseArgs(process.argv.slice(2));
  if (opts.help) {
    usage();
    return;
  }
  const manifest = JSON.parse(fs.readFileSync(opts.manifest, "utf8"));

  if (opts.deps) {
    const pboDir = path.join(opts.workspaceRoot, "purescript-backend-optimizer");
    const muDir = path.join(opts.workspaceRoot, "mu");
    const kernelDir = path.join(opts.workspaceRoot, "purwgsl");
    const tasks = [
      fetchRepo(pboDir, manifest.optimizer),
      fetchRepo(muDir, manifest.frontend),
    ];
    if (manifest.kernel) {
      tasks.push(fetchRepo(kernelDir, manifest.kernel));
    }
    await Promise.all(tasks);
    ensureSymlink("purescript-backend-optimizer", path.join(opts.workspaceRoot, "purescript-backend-optimizer-purust"));
    ensureSymlink("mu", path.join(opts.workspaceRoot, "mu-purust"));
    const kernelNote = manifest.kernel ? ` and purwgsl (${manifest.kernel.rev.slice(0, 12)})` : "";
    console.log(`Fetched pinned mu (${manifest.frontend.rev.slice(0, 12)}), PBO (${manifest.optimizer.rev.slice(0, 12)})${kernelNote}.`);
  }

  if (opts.withPurescript) {
    const pursDir = path.join(opts.workspaceRoot, "purescript");
    await fetchRepo(pursDir, manifest.compiler);
    console.log(`Fetched pinned purescript fixtures (${manifest.compiler.rev.slice(0, 12)}).`);
  }

  if (opts.polypursDir) {
    await fetchRepo(opts.polypursDir, manifest.benchmark.polypurs);
    console.log(`Fetched pinned polypurs (${manifest.benchmark.polypurs.rev.slice(0, 12)}).`);
  }

  if (opts.libs) {
    const allLibs = manifest.libraries ?? {};
    let selectedNames;
    if (opts.libs === "all") selectedNames = Object.keys(allLibs).sort();
    else if (opts.libs === "core") selectedNames = CORE_PACKAGES.filter((n) => Object.hasOwn(allLibs, n));
    else {
      selectedNames = opts.libs
        .split(",")
        .map((s) => s.trim())
        .filter(Boolean);
      for (const name of selectedNames) {
        if (!Object.hasOwn(allLibs, name)) {
          throw new Error(`Requested library '${name}' is not declared in bootstrap-sources.json`);
        }
      }
    }
    fs.mkdirSync(opts.libRoot, { recursive: true });
    const fetched = await runPool(
      selectedNames.map((name) => [name, allLibs[name]]),
      opts.jobs,
      ([name, entry]) => fetchRepo(path.join(opts.libRoot, `purust-${name}`), entry),
    );
    console.log(`Prepared ${selectedNames.length} purust-* libraries (${fetched} fetched/updated) in ${opts.libRoot}.`);
  }

  if (opts.verifyLibs) {
    const count = verifyLibraryPins(manifest, opts.verifyLibs);
    console.log(`Verified ${count} purust-* library pins in ${opts.verifyLibs}.`);
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main().catch((err) => {
    console.error(`[fetch-bootstrap] ${err.message}`);
    process.exitCode = 1;
  });
}
