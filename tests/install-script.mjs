// End-to-end verification of install.sh against --from-file and a local
// loopback HTTP server (release download, SHA-256 verification, and tamper rejection).
import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import http from "node:http";
import { arch, platform, tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../", import.meta.url));
const script = join(root, "install.sh");

function spawnAsync(cmd, args, opts = {}) {
  return new Promise((resolve, reject) => {
    const child = spawn(cmd, args, { stdio: ["ignore", "pipe", "pipe"], ...opts });
    let stdout = "";
    let stderr = "";
    child.stdout.setEncoding("utf8");
    child.stderr.setEncoding("utf8");
    child.stdout.on("data", (d) => {
      stdout += d;
    });
    child.stderr.on("data", (d) => {
      stderr += d;
    });
    const timer = setTimeout(() => {
      child.kill("SIGKILL");
      reject(new Error(`Timed out: ${cmd} ${args.join(" ")}`));
    }, opts.timeout ?? 15_000);
    child.on("error", (err) => {
      clearTimeout(timer);
      reject(err);
    });
    child.on("close", (status) => {
      clearTimeout(timer);
      resolve({ status, stdout, stderr });
    });
  });
}

function currentTarget() {
  const osId = platform() === "darwin" ? "darwin" : platform() === "linux" ? "linux" : null;
  const archId = arch() === "arm64" ? "arm64" : arch() === "x64" ? "amd64" : null;
  assert.ok(osId && archId, `Unsupported host platform for test: ${platform()}-${arch()}`);
  return `${osId}-${archId}`;
}

test("install.sh --help exits 0 and documents options", () => {
  const res = spawnSync("sh", [script, "--help"], { encoding: "utf8" });
  assert.equal(res.status, 0, res.stderr);
  assert.match(res.stdout, /--version/);
  assert.match(res.stdout, /--dir/);
  assert.match(res.stdout, /--from-file/);
  assert.match(res.stdout, /PURUST_INSTALL_DIR/);
});

test("install.sh --from-file installs an executable binary cleanly", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-install-file-"));
  try {
    const srcBin = join(work, "fake-purust");
    writeFileSync(srcBin, "#!/bin/sh\necho purust 1.0.0\n");
    chmodSync(srcBin, 0o755);
    const destDir = join(work, "bin");
    const res = spawnSync("sh", [script, "--from-file", srcBin, "--dir", destDir], { encoding: "utf8" });
    assert.equal(res.status, 0, res.stderr);
    const installed = join(destDir, "purust");
    assert.ok(existsSync(installed));
    const run = spawnSync(installed, ["--version"], { encoding: "utf8" });
    assert.equal(run.status, 0);
    assert.equal(run.stdout.trim(), "purust 1.0.0");
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("install.sh verifies SHA-256 checksums and rejects tampered binaries over HTTP", async () => {
  const target = currentTarget();
  const version = "1.0.0";
  const asset = `purust-${version}-${target}`;
  const sums = `${asset}-SHA256SUMS`;
  const payload = Buffer.from("#!/bin/sh\necho purust 1.0.0\n", "utf8");
  const goodHash = createHash("sha256").update(payload).digest("hex");
  const badHash = "0".repeat(64);
  let serveBadSum = false;

  const server = http.createServer((req, res) => {
    if (req.url === "/releases/latest") {
      res.writeHead(302, { Location: `/releases/tag/v${version}` });
      res.end();
      return;
    }
    if (req.url === `/releases/tag/v${version}`) {
      res.writeHead(200);
      res.end("ok");
      return;
    }
    if (req.url === `/releases/download/v${version}/${asset}`) {
      res.writeHead(200, { "Content-Type": "application/octet-stream" });
      res.end(payload);
      return;
    }
    if (req.url === `/releases/download/v${version}/${sums}`) {
      res.writeHead(200, { "Content-Type": "text/plain" });
      res.end(`${serveBadSum ? badHash : goodHash}  ${asset}\n`);
      return;
    }
    res.writeHead(404);
    res.end("not found");
  });

  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const { port } = server.address();
  const baseUrl = `http://127.0.0.1:${port}`;
  const work = mkdtempSync(join(tmpdir(), "purust-install-http-"));

  try {
    // 1. Valid latest redirect + checksum verification
    const goodDir = join(work, "good");
    const ok = await spawnAsync("sh", [script, "--base-url", baseUrl, "--dir", goodDir], {
      env: { ...process.env, PURUST_VERSION: "" },
    });
    assert.equal(ok.status, 0, `${ok.stdout}\n${ok.stderr}`);
    assert.match(ok.stdout, /Verified SHA-256 checksum/);
    assert.equal(readFileSync(join(goodDir, "purust"), "utf8"), payload.toString("utf8"));

    // 2. Tampered checksum MUST fail and NOT install binary
    serveBadSum = true;
    const badDir = join(work, "bad");
    const fail = await spawnAsync("sh", [script, "--base-url", baseUrl, "--version", version, "--dir", badDir]);
    assert.notEqual(fail.status, 0, "Tampered checksum should have failed");
    assert.match(fail.stderr, /SHA-256 mismatch/);
    assert.equal(existsSync(join(badDir, "purust")), false, "Tampered binary must not be installed");
  } finally {
    server.close();
    rmSync(work, { recursive: true, force: true });
  }
});
