#!/usr/bin/env node
// Select and download the latest non-expired GitHub Actions artifact for the
// current workflow run whose attempt number is <= GITHUB_RUN_ATTEMPT and whose
// head_sha matches GITHUB_SHA. Supports targeted retries cleanly.
import { execFileSync } from "node:child_process";
import { mkdirSync } from "node:fs";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";

export function selectLatestArtifact(artifacts, { prefix, sha, maxAttempt }) {
  const escaped = prefix.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  const pattern = new RegExp(`^${escaped}-attempt-([1-9][0-9]*)$`);
  let best = null;
  for (const item of artifacts) {
    if (!item || item.expired) continue;
    if (sha && item.head_sha !== sha) continue;
    const match = pattern.exec(item.name ?? "");
    if (!match) continue;
    const attempt = Number(match[1]);
    if (attempt <= maxAttempt && (!best || attempt > best.attempt)) {
      best = { attempt, name: item.name };
    }
  }
  return best;
}

function parseArgs(argv) {
  const opts = { prefix: null, exact: null, dir: null, printOnly: false };
  for (let i = 0; i < argv.length; i += 1) {
    const a = argv[i];
    if (a === "--prefix") opts.prefix = argv[++i];
    else if (a === "--exact") opts.exact = argv[++i];
    else if (a === "--dir") opts.dir = resolve(argv[++i]);
    else if (a === "--print-only") opts.printOnly = true;
    else throw new Error(`Unknown option: ${a}`);
  }
  if (!opts.prefix && !opts.exact) throw new Error("Provide --prefix <name> or --exact <name>");
  if (!opts.printOnly && !opts.dir) throw new Error("--dir <path> is required unless --print-only is set");
  return opts;
}

function listRunArtifacts(repo, runId) {
  const raw = execFileSync(
    "gh",
    [
      "api",
      `repos/${repo}/actions/runs/${runId}/artifacts?per_page=100`,
      "--paginate",
      "--jq",
      ".artifacts[] | {name, expired, head_sha: .workflow_run.head_sha}",
    ],
    { encoding: "utf8", maxBuffer: 16 * 1024 * 1024 },
  );
  return raw
    .split(/\r?\n/)
    .filter((line) => line.trim())
    .map((line) => JSON.parse(line));
}

function main() {
  const opts = parseArgs(process.argv.slice(2));
  const repo = process.env.GITHUB_REPOSITORY;
  const runId = process.env.GITHUB_RUN_ID;
  const sha = process.env.GITHUB_SHA;
  const maxAttempt = Number(process.env.GITHUB_RUN_ATTEMPT || "1");
  if (!repo || !runId) throw new Error("GITHUB_REPOSITORY and GITHUB_RUN_ID are required");

  let selectedName = opts.exact;
  if (!selectedName) {
    const artifacts = listRunArtifacts(repo, runId);
    const best = selectLatestArtifact(artifacts, { prefix: opts.prefix, sha, maxAttempt });
    if (!best) {
      throw new Error(
        `No non-expired artifact matching ${opts.prefix}-attempt-* found for run ${runId} (sha ${sha}, attempt <= ${maxAttempt})`,
      );
    }
    selectedName = best.name;
  }

  if (opts.printOnly) {
    process.stdout.write(`${selectedName}\n`);
    return;
  }

  mkdirSync(opts.dir, { recursive: true });
  console.log(`Downloading artifact ${selectedName} into ${opts.dir}`);
  execFileSync("gh", ["run", "download", runId, "--repo", repo, "--name", selectedName, "--dir", opts.dir], {
    stdio: "inherit",
  });
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main();
}
