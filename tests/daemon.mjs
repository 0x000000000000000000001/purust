// End-to-end tests for the opt-in persistent Unix-socket build daemon
// (`purust daemon start|stop|status`, `purust --daemon`, `PURUST_DAEMON=1`).
// Covers lifecycle, byte-for-byte parity against cold CLI builds, Cargo mtime
// preservation, LRU workspace eviction, JS fallback, idle auto-shutdown, and
// SIGTERM socket cleanup.
import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  statSync,
  utimesSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../", import.meta.url));
const launcher = join(root, "bin/purust");
const nativeBin = join(root, "bin/purust-native");
const hasNative = existsSync(nativeBin);
const isUnix = process.platform !== "win32";

function runBin(args, cwd, envOverrides = {}) {
  const env = {
    ...process.env,
    PURUST_JS: "0",
    PURUST_DAEMON: "",
    PURUST_DAEMON_SOCKET: "",
    CI: "",
    ...envOverrides,
  };
  const result = spawnSync(launcher, args, {
    cwd,
    env,
    encoding: "utf8",
    timeout: 180_000,
    maxBuffer: 16 * 1024 * 1024,
  });
  assert.ifError(result.error);
  assert.equal(result.signal, null, result.stdout + result.stderr);
  return result;
}

function writeSource(filePath, content, bumpSec = 0) {
  writeFileSync(filePath, content, "utf8");
  if (bumpSec > 0) {
    const t = new Date(Date.now() + bumpSec * 1000);
    utimesSync(filePath, t, t);
  }
}

function collectRustWorkspace(dir, base = dir, out = {}) {
  if (!existsSync(dir)) return out;
  for (const entry of readdirSync(dir, { withFileTypes: true }).sort((a, b) => a.name.localeCompare(b.name))) {
    if (entry.name === "target" || entry.name === "Cargo.lock" || entry.name.startsWith(".")) continue;
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      collectRustWorkspace(full, base, out);
    } else if (entry.name.endsWith(".rs") || entry.name === "Cargo.toml") {
      out[full.slice(base.length + 1)] = readFileSync(full);
    }
  }
  return out;
}

function collectMtimes(dir, base = dir, out = {}) {
  if (!existsSync(dir)) return out;
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (entry.name === "target" || entry.name === "Cargo.lock" || entry.name.startsWith(".")) continue;
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      collectMtimes(full, base, out);
    } else if (entry.name.endsWith(".rs") || entry.name === "Cargo.toml") {
      out[full.slice(base.length + 1)] = statSync(full).mtimeMs;
    }
  }
  return out;
}

function assertWorkspaceParity(daemonOut, coldOut, label) {
  const leftDir = join(daemonOut, "purust_output");
  const rightDir = join(coldOut, "purust_output");
  const left = collectRustWorkspace(leftDir);
  const right = collectRustWorkspace(rightDir);
  const leftKeys = Object.keys(left).sort();
  const rightKeys = Object.keys(right).sort();
  assert.deepEqual(leftKeys, rightKeys, `${label}: emitted file sets differ`);
  assert.ok(leftKeys.length > 0, `${label}: expected emitted Rust files`);
  for (const rel of leftKeys) {
    assert.ok(
      left[rel].equals(right[rel]),
      `${label}: byte mismatch in ${rel}`,
    );
  }
}

function createStarterProject(dir) {
  mkdirSync(join(dir, "src"), { recursive: true });
  writeSource(
    join(dir, "spago.yaml"),
    [
      "package:",
      "  name: daemon-fixture",
      "  dependencies: []",
      "",
    ].join("\n"),
  );
  writeSource(
    join(dir, "src/Util.purs"),
    [
      "module Util (decorate, addInt) where",
      "",
      "foreign import wrapTag :: String -> String -> String",
      "foreign import addIntImpl :: Int -> Int -> Int",
      "",
      "decorate :: String -> String",
      "decorate s = wrapTag \"v1\" s",
      "",
      "addInt :: Int -> Int -> Int",
      "addInt = addIntImpl",
      "",
    ].join("\n"),
  );
  writeSource(
    join(dir, "src/Util.rs"),
    [
      "pub fn wrapTag(tag: &str, msg: &str) -> String {",
      "    format!(\"<{tag}:{msg}>\")",
      "}",
      "",
      "pub fn addIntImpl(a: i32, b: i32) -> i32 {",
      "    a.wrapping_add(b)",
      "}",
      "",
    ].join("\n"),
  );
  writeSource(
    join(dir, "src/Main.purs"),
    [
      "module Main (main) where",
      "",
      "import Util (decorate, addInt)",
      "",
      "foreign import data Effect :: Type -> Type",
      "data Unit = Unit",
      "foreign import printLine :: String -> Int -> Effect Unit",
      "",
      "main :: Effect Unit",
      "main = printLine (decorate \"hello\") (addInt 20 22)",
      "",
    ].join("\n"),
  );
  writeSource(
    join(dir, "src/Main.rs"),
    [
      "pub fn printLine(msg: &str, n: i32) {",
      "    println!(\"{msg}|{n}\");",
      "}",
      "",
    ].join("\n"),
  );
}

function waitMs(ms) {
  Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms);
}

test("JS host --daemon falls back cleanly to local execution and rejects conflicting daemon flags", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-js-"));
  try {
    createStarterProject(work);
    const conflict = runBin(["--daemon", "--no-daemon", "--main", "Main"], work, { PURUST_JS: "1" });
    assert.notEqual(conflict.status, 0);
    assert.match(conflict.stderr, /--daemon and --no-daemon cannot be used together/);

    const watchConflict = runBin(["--daemon", "--watch", "--main", "Main"], work, { PURUST_JS: "1" });
    assert.notEqual(watchConflict.status, 0);
    assert.match(watchConflict.stderr, /--daemon and --watch cannot be used together/);

    if (hasNative) {
      const nativeWatchConflict = runBin(["--daemon", "--watch", "--main", "Main"], work);
      assert.notEqual(nativeWatchConflict.status, 0);
      assert.match(nativeWatchConflict.stderr, /--daemon and --watch cannot be used together/);
    }

    const jsFallback = runBin(
      ["--daemon", "--dev", "--main", "Main", "--output", "out-js", "-q"],
      work,
      { PURUST_JS: "1" },
    );
    assert.equal(jsFallback.status, 0, jsFallback.stdout + jsFallback.stderr);
    assert.ok(existsSync(join(work, "out-js/purust_output/Cargo.toml")));
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("daemon lifecycle (start, idempotent start, status, stop, socket permissions)", { skip: !hasNative || !isUnix }, () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-life-"));
  const sock = join(work, "life.sock");
  try {
    // Stopped initially
    const st0 = runBin(["daemon", "status", "--socket", sock], work);
    assert.notEqual(st0.status, 0);
    assert.match(st0.stdout, /not running/);

    // Start
    const start1 = runBin(["daemon", "start", "--socket", sock], work);
    assert.equal(start1.status, 0, start1.stdout + start1.stderr);
    assert.match(start1.stdout, /purust daemon started \(pid=\d+/);
    const pid1 = start1.stdout.match(/pid=(\d+)/)[1];
    assert.ok(existsSync(sock), "socket file must exist after start");
    assert.equal(statSync(sock).mode & 0o777, 0o600, "socket permissions must be 0600");

    // Idempotent start
    const start2 = runBin(["daemon", "start", "--socket", sock], work);
    assert.equal(start2.status, 0, start2.stdout + start2.stderr);
    assert.match(start2.stdout, /already running/);
    assert.equal(start2.stdout.match(/pid=(\d+)/)[1], pid1);

    // Status running
    const st1 = runBin(["daemon", "status", "--socket", sock], work);
    assert.equal(st1.status, 0, st1.stdout + st1.stderr);
    assert.match(st1.stdout, /purust daemon running/);
    assert.equal(st1.stdout.match(/pid=(\d+)/)[1], pid1);

    // Stop
    const stop1 = runBin(["daemon", "stop", "--socket", sock], work);
    assert.equal(stop1.status, 0, stop1.stdout + stop1.stderr);
    assert.match(stop1.stdout, /purust daemon stopped/);
    assert.ok(!existsSync(sock), "socket file must be removed after stop");

    // Status stopped again + idempotent stop
    const st2 = runBin(["daemon", "status", "--socket", sock], work);
    assert.notEqual(st2.status, 0);
    const stop2 = runBin(["daemon", "stop", "--socket", sock], work);
    assert.equal(stop2.status, 0);
    assert.match(stop2.stdout, /not running/);
  } finally {
    runBin(["daemon", "stop", "--socket", sock], work);
    rmSync(work, { recursive: true, force: true });
  }
});

test("daemon byte-for-byte parity matrix, mtime preservation, and Cargo binary build", { skip: !hasNative || !isUnix }, () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-parity-"));
  const sock = join(work, "parity.sock");
  const dOut = join(work, "out-daemon");
  const cOut = join(work, "out-cold");
  try {
    createStarterProject(work);
    const startRes = runBin(["daemon", "start", "--socket", sock], work);
    assert.equal(startRes.status, 0, startRes.stdout + startRes.stderr);

    const buildDaemon = (extraArgs) =>
      runBin(["--daemon", "--socket", sock, "--main", "Main", "--output", dOut, "-q", ...extraArgs], work);
    const buildCold = (extraArgs) => {
      rmSync(cOut, { recursive: true, force: true });
      return runBin(["--no-daemon", "--force", "--main", "Main", "--output", cOut, "-q", ...extraArgs], work, {
        PURUST_NO_CACHE: "1",
      });
    };

    // 1. Initial --dev build
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "initial --dev build");

    // 2. No-op rebuild preserves ALL .rs and Cargo.toml mtimes
    const mtimesBeforeNoop = collectMtimes(join(dOut, "purust_output"));
    waitMs(30);
    const tNoop0 = performance.now();
    const noopRes = buildDaemon(["--dev"]);
    const noopMs = performance.now() - tNoop0;
    assert.equal(noopRes.status, 0, noopRes.stderr);
    const mtimesAfterNoop = collectMtimes(join(dOut, "purust_output"));
    assert.deepEqual(mtimesAfterNoop, mtimesBeforeNoop, "no-op must not rewrite any .rs or Cargo.toml");
    assertWorkspaceParity(dOut, cOut, "--dev no-op");
    assert.ok(noopMs < 2000, `no-op took unexpectedly long: ${noopMs.toFixed(1)} ms`);

    // 3. Single-file literal edit in Main.purs preserves Purs_Util mtimes
    const utilRsPath = join(dOut, "purust_output/Purs_Util/src/lib.rs");
    const utilMtimeBefore = statSync(utilRsPath).mtimeMs;
    waitMs(30);
    writeSource(
      join(work, "src/Main.purs"),
      readFileSync(join(work, "src/Main.purs"), "utf8").replace("\"hello\"", "\"world\""),
      2,
    );
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "literal edit in Main.purs");
    assert.equal(
      statSync(utilRsPath).mtimeMs,
      utilMtimeBefore,
      "editing Main.purs must preserve unchanged Purs_Util/src/lib.rs mtime",
    );

    // 4. Structural interface change in Util.purs
    writeSource(
      join(work, "src/Util.purs"),
      [
        "module Util (decorate, addInt, suffix) where",
        "",
        "foreign import wrapTag :: String -> String -> String",
        "foreign import addIntImpl :: Int -> Int -> Int",
        "",
        "decorate :: String -> String",
        "decorate s = wrapTag \"v2\" s",
        "",
        "addInt :: Int -> Int -> Int",
        "addInt = addIntImpl",
        "",
        "suffix :: String",
        "suffix = \"!\"",
        "",
      ].join("\n"),
      4,
    );
    writeSource(
      join(work, "src/Main.purs"),
      [
        "module Main (main) where",
        "",
        "import Util (decorate, addInt, suffix)",
        "",
        "foreign import data Effect :: Type -> Type",
        "data Unit = Unit",
        "foreign import printLine :: String -> Int -> Effect Unit",
        "",
        "main :: Effect Unit",
        "main = printLine (decorate suffix) (addInt 100 23)",
        "",
      ].join("\n"),
      4,
    );
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "structural interface edit in Util.purs");

    // 5. FFI .rs edit in Util.rs
    writeSource(
      join(work, "src/Util.rs"),
      [
        "pub fn wrapTag(tag: &str, msg: &str) -> String {",
        "    format!(\"[{tag}={msg}]\")",
        "}",
        "",
        "pub fn addIntImpl(a: i32, b: i32) -> i32 {",
        "    a.wrapping_add(b).wrapping_add(1)",
        "}",
        "",
      ].join("\n"),
      6,
    );
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "FFI .rs edit in Util.rs");

    // 6. Add a brand-new module src/Extra.purs
    writeSource(
      join(work, "src/Extra.purs"),
      [
        "module Extra (bonus) where",
        "",
        "bonus :: Int",
        "bonus = 7",
        "",
      ].join("\n"),
      8,
    );
    writeSource(
      join(work, "src/Main.purs"),
      [
        "module Main (main) where",
        "",
        "import Extra (bonus)",
        "import Util (decorate, addInt, suffix)",
        "",
        "foreign import data Effect :: Type -> Type",
        "data Unit = Unit",
        "foreign import printLine :: String -> Int -> Effect Unit",
        "",
        "main :: Effect Unit",
        "main = printLine (decorate suffix) (addInt bonus 35)",
        "",
      ].join("\n"),
      8,
    );
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "adding new module Extra.purs");

    // 7. Remove src/Extra.purs
    rmSync(join(work, "src/Extra.purs"));
    writeSource(
      join(work, "src/Main.purs"),
      [
        "module Main (main) where",
        "",
        "import Util (decorate, addInt, suffix)",
        "",
        "foreign import data Effect :: Type -> Type",
        "data Unit = Unit",
        "foreign import printLine :: String -> Int -> Effect Unit",
        "",
        "main :: Effect Unit",
        "main = printLine (decorate suffix) (addInt 40 2)",
        "",
      ].join("\n"),
      10,
    );
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "removing module Extra.purs");

    // 8. Type error propagation + recovery
    const goodUtil = readFileSync(join(work, "src/Util.purs"), "utf8");
    writeSource(join(work, "src/Util.purs"), goodUtil + "\nbroken :: Int\nbroken = \"nope\"\n", 12);
    const errRes = buildDaemon(["--dev"]);
    assert.notEqual(errRes.status, 0, "type error must return non-zero exit code");
    assert.ok(errRes.stderr.length > 0, "type error must report diagnostics on stderr");
    writeSource(join(work, "src/Util.purs"), goodUtil, 14);
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "recovery after type error");

    // 9. Option switches: --dev -> --release -> --threaded --dev -> --dev
    assert.equal(buildDaemon(["--release"]).status, 0);
    assert.equal(buildCold(["--release"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "switch to --release");

    const relMtimes = collectMtimes(join(dOut, "purust_output"));
    waitMs(30);
    assert.equal(buildDaemon(["--release"]).status, 0);
    assert.deepEqual(collectMtimes(join(dOut, "purust_output")), relMtimes, "--release no-op preserves mtimes");

    assert.equal(buildDaemon(["--dev", "--threaded"]).status, 0);
    assert.equal(buildCold(["--dev", "--threaded"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "switch to --dev --threaded");

    assert.equal(buildDaemon(["--dev"]).status, 0);
    assert.equal(buildCold(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "switch back to --dev");

    // 10. External rm -rf output recovery
    rmSync(dOut, { recursive: true, force: true });
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "recovery after rm -rf output");

    // 11. External rm -rf output/purust_output recovery (keeping .mu-cache/.purust-cache)
    rmSync(join(dOut, "purust_output"), { recursive: true, force: true });
    assert.equal(buildDaemon(["--dev"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "recovery after rm -rf output/purust_output");

    // 12. Full Cargo build (-o app) + no-op binary preservation + external deletion recovery
    const binPath = join(work, "app-bin");
    const cargoBuild1 = buildDaemon(["--dev", "-o", binPath]);
    assert.equal(cargoBuild1.status, 0, cargoBuild1.stdout + cargoBuild1.stderr);
    assert.equal(execFileSync(binPath, [], { encoding: "utf8" }).trim(), "[v2=!]|43");

    const binMtime1 = statSync(binPath).mtimeMs;
    waitMs(30);
    const cargoNoop = buildDaemon(["--dev", "-o", binPath]);
    assert.equal(cargoNoop.status, 0, cargoNoop.stderr);
    assert.equal(statSync(binPath).mtimeMs, binMtime1, "no-op -o build must not rewrite binary");

    rmSync(binPath);
    const cargoReinstall = buildDaemon(["--dev", "-o", binPath]);
    assert.equal(cargoReinstall.status, 0, cargoReinstall.stderr);
    assert.equal(execFileSync(binPath, [], { encoding: "utf8" }).trim(), "[v2=!]|43");

    // 13. Root Cargo.toml edit + env var forwarding (`PURUST_RELEASE_LTO=off`) invalidate no-op
    writeSource(join(work, "Cargo.toml"), "[dependencies]\n# daemon cargo.toml watch test\n", 16);
    assert.equal(buildDaemon(["--release"]).status, 0);
    assert.equal(buildCold(["--release"]).status, 0);
    assertWorkspaceParity(dOut, cOut, "root Cargo.toml change");

    const ltoDaemon = runBin(
      ["--daemon", "--socket", sock, "--release", "--main", "Main", "--output", dOut, "-q"],
      work,
      { PURUST_RELEASE_LTO: "off" },
    );
    assert.equal(ltoDaemon.status, 0, ltoDaemon.stderr);
    rmSync(cOut, { recursive: true, force: true });
    const ltoCold = runBin(
      ["--no-daemon", "--force", "--release", "--main", "Main", "--output", cOut, "-q"],
      work,
      { PURUST_NO_CACHE: "1", PURUST_RELEASE_LTO: "off" },
    );
    assert.equal(ltoCold.status, 0, ltoCold.stderr);
    assertWorkspaceParity(dOut, cOut, "PURUST_RELEASE_LTO=off env forwarding");
  } finally {
    runBin(["daemon", "stop", "--socket", sock], work);
    rmSync(work, { recursive: true, force: true });
  }
});

test("auto-start, PURUST_DAEMON=1 / CI=true / --no-daemon precedence, and LRU workspace cap", { skip: !hasNative || !isUnix }, () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-env-"));
  const sockAuto = join(work, "auto.sock");
  const sockEnv = join(work, "env.sock");
  const sockBlocked = join(work, "blocked.sock");
  try {
    createStarterProject(work);

    // 1. Opt-in by default: plain build starts NO daemon
    const plain = runBin(["--dev", "--main", "Main", "--output", "out-plain", "-q"], work, {
      PURUST_DAEMON_SOCKET: sockBlocked,
    });
    assert.equal(plain.status, 0, plain.stderr);
    assert.ok(!existsSync(sockBlocked), "default build must not create a daemon socket");

    // 2. PURUST_DAEMON=1 ignored when CI=true or --no-daemon
    const ciBuild = runBin(["--dev", "--main", "Main", "--output", "out-ci", "-q"], work, {
      PURUST_DAEMON: "1",
      PURUST_DAEMON_SOCKET: sockBlocked,
      CI: "true",
    });
    assert.equal(ciBuild.status, 0, ciBuild.stderr);
    assert.ok(!existsSync(sockBlocked), "CI=true must suppress PURUST_DAEMON=1");

    const noDaemonBuild = runBin(["--no-daemon", "--dev", "--main", "Main", "--output", "out-nd", "-q"], work, {
      PURUST_DAEMON: "1",
      PURUST_DAEMON_SOCKET: sockBlocked,
    });
    assert.equal(noDaemonBuild.status, 0, noDaemonBuild.stderr);
    assert.ok(!existsSync(sockBlocked), "--no-daemon must override PURUST_DAEMON=1");

    // 3. Auto-start on first --daemon invocation without prior `daemon start`
    const auto1 = runBin(["--daemon", "--socket", sockAuto, "--dev", "--main", "Main", "--output", "out-auto", "-q"], work);
    assert.equal(auto1.status, 0, auto1.stdout + auto1.stderr);
    const stAuto = runBin(["daemon", "status", "--socket", sockAuto], work);
    assert.equal(stAuto.status, 0, stAuto.stdout + stAuto.stderr);
    assert.match(stAuto.stdout, /running/);

    // 4. PURUST_DAEMON=1 auto-starts and serves 5 distinct workspaces with LRU cap <= 4
    for (let i = 0; i < 5; i++) {
      const wsDir = join(work, `ws-${i}`);
      createStarterProject(wsDir);
      const r = runBin(["--dev", "--main", "Main", "-q"], wsDir, {
        PURUST_DAEMON: "1",
        PURUST_DAEMON_SOCKET: sockEnv,
      });
      assert.equal(r.status, 0, `ws-${i}: ${r.stderr}`);
    }
    const stEnv = runBin(["daemon", "status", "--socket", sockEnv], work);
    assert.equal(stEnv.status, 0, stEnv.stdout + stEnv.stderr);
    const wsMatch = stEnv.stdout.match(/workspaces=(\d+)/);
    assert.ok(wsMatch, `expected workspaces=<n> in status: ${stEnv.stdout}`);
    assert.ok(Number(wsMatch[1]) <= 4, `expected LRU cap <= 4, got ${wsMatch[1]}`);
  } finally {
    runBin(["daemon", "stop", "--socket", sockAuto], work);
    runBin(["daemon", "stop", "--socket", sockEnv], work);
    rmSync(work, { recursive: true, force: true });
  }
});

test("idle auto-shutdown (PURUST_DAEMON_IDLE_SECS=2) and SIGTERM cleanup unlink socket", { skip: !hasNative || !isUnix }, () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-idle-"));
  const sockIdle = join(work, "idle.sock");
  const sockSig = join(work, "sig.sock");
  try {
    // 1. Idle auto-shutdown
    const startIdle = runBin(["daemon", "start", "--socket", sockIdle], work, {
      PURUST_DAEMON_IDLE_SECS: "2",
    });
    assert.equal(startIdle.status, 0, startIdle.stdout + startIdle.stderr);
    assert.ok(existsSync(sockIdle), "idle daemon socket must exist after start");

    let exited = false;
    for (let i = 0; i < 40; i++) {
      waitMs(150);
      if (!existsSync(sockIdle)) {
        exited = true;
        break;
      }
    }
    assert.ok(exited, "daemon must auto-shutdown and unlink socket after idle timeout");
    const stAfter = runBin(["daemon", "status", "--socket", sockIdle], work);
    assert.notEqual(stAfter.status, 0, "status must report not running after idle auto-shutdown");

    // 2. SIGTERM cleanup with idle timeout disabled (0)
    const startSig = runBin(["daemon", "start", "--socket", sockSig], work, {
      PURUST_DAEMON_IDLE_SECS: "0",
    });
    assert.equal(startSig.status, 0, startSig.stdout + startSig.stderr);
    const pid = Number(startSig.stdout.match(/pid=(\d+)/)[1]);
    assert.ok(pid > 0);
    process.kill(pid, "SIGTERM");

    let sigCleaned = false;
    for (let i = 0; i < 30; i++) {
      waitMs(100);
      if (!existsSync(sockSig)) {
        sigCleaned = true;
        break;
      }
    }
    assert.ok(sigCleaned, "SIGTERM must unlink daemon socket cleanly");
  } finally {
    runBin(["daemon", "stop", "--socket", sockIdle], work);
    runBin(["daemon", "stop", "--socket", sockSig], work);
    rmSync(work, { recursive: true, force: true });
  }
});

test("interactive TTY tip appears only when PS phase >= 250ms without --daemon/-q/--json-errors/--no-daemon/CI", { skip: !hasNative || !isUnix }, (t) => {
  const pyCheck = spawnSync("python3", ["--version"], { encoding: "utf8" });
  if (pyCheck.status !== 0) {
    t.skip("python3 unavailable for PTY check");
    return;
  }
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-tip-"));
  try {
    mkdirSync(join(work, "src"), { recursive: true });
    writeSource(join(work, "spago.yaml"), "package:\n  name: tip-fixture\n  dependencies: []\n");
    const imports = [];
    for (let i = 0; i < 160; i++) {
      const fns = Array.from({ length: 20 }, (_, j) => `f${i}_${j} :: Int -> Int\nf${i}_${j} x = x`).join("\n");
      writeSource(join(work, `src/M${i}.purs`), `module M${i} where\n${fns}\n`);
      imports.push(`import M${i} (f${i}_0)`);
    }
    writeSource(
      join(work, "src/Main.purs"),
      [
        "module Main where",
        ...imports,
        "foreign import data Effect :: Type -> Type",
        "data Unit = Unit",
        "foreign import noop :: Int -> Effect Unit",
        "main :: Effect Unit",
        "main = noop (f0_0 1)",
        "",
      ].join("\n"),
    );
    writeSource(join(work, "src/Main.rs"), "pub fn noop(_: i32) {}\n");

    const runPty = (args, envExtra = {}) => {
      const py = [
        "import json, os, pty, select, subprocess, sys",
        "args = json.loads(sys.argv[1])",
        "extra = json.loads(sys.argv[2])",
        "master, slave = pty.openpty()",
        "env = {**os.environ, 'PURUST_DAEMON': '', 'CI': '', 'PURUST_JOBS': '1', **extra}",
        "p = subprocess.Popen(args, env=env, stdin=slave, stdout=slave, stderr=slave, close_fds=True)",
        "os.close(slave)",
        "buf = bytearray()",
        "while True:",
        "    r, _, _ = select.select([master], [], [], 0.2)",
        "    if r:",
        "        try:",
        "            chunk = os.read(master, 4096)",
        "            if not chunk: break",
        "            buf.extend(chunk)",
        "        except OSError: break",
        "    elif p.poll() is not None: break",
        "os.close(master)",
        "p.wait()",
        "sys.stdout.write(json.dumps({'code': p.returncode, 'out': buf.decode('utf-8', 'replace')}))",
      ].join("\n");
      const r = spawnSync("python3", ["-c", py, JSON.stringify([nativeBin, ...args]), JSON.stringify(envExtra)], {
        cwd: work,
        encoding: "utf8",
        timeout: 60_000,
      });
      assert.equal(r.status, 0, r.stderr);
      return JSON.parse(r.stdout);
    };

    const common = ["--force", "--release", "--censor-codes", "UnusedExplicitImport", "--main", "Main"];
    const ttyDef = runPty([...common, "--output", "out-tty"]);
    assert.equal(ttyDef.code, 0, ttyDef.out);
    assert.match(ttyDef.out, /tip: pass --daemon \(or set PURUST_DAEMON=1\) for faster incremental rebuilds/);

    const ttyQuiet = runPty([...common, "--output", "out-q", "-q"]);
    assert.equal(ttyQuiet.code, 0, ttyQuiet.out);
    assert.doesNotMatch(ttyQuiet.out, /tip: pass --daemon/);

    const ttyNoDaemon = runPty([...common, "--output", "out-nd", "--no-daemon"]);
    assert.equal(ttyNoDaemon.code, 0, ttyNoDaemon.out);
    assert.doesNotMatch(ttyNoDaemon.out, /tip: pass --daemon/);

    const ttyCi = runPty([...common, "--output", "out-ci"], { CI: "true" });
    assert.equal(ttyCi.code, 0, ttyCi.out);
    assert.doesNotMatch(ttyCi.out, /tip: pass --daemon/);

    const ttyJson = runPty([...common, "--output", "out-json", "--json-errors"]);
    assert.equal(ttyJson.code, 0, ttyJson.out);
    assert.doesNotMatch(ttyJson.out, /tip: pass --daemon/);

    const pipeRes = runBin([...common, "--output", "out-pipe"], work, { PURUST_JOBS: "1" });
    assert.equal(pipeRes.status, 0, pipeRes.stderr);
    assert.doesNotMatch(pipeRes.stderr, /tip: pass --daemon/);
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("daemon invalidates nested new dirs, newly imported pruned modules, and wiped output", { skip: !hasNative || !isUnix }, () => {
  const work = mkdtempSync(join(tmpdir(), "purust-daemon-inval-"));
  const sock = join(work, "inval.sock");
  try {
    mkdirSync(join(work, "src", "App"), { recursive: true });
    writeSource(
      join(work, "spago.yaml"),
      ["package:", "  name: daemon-inval-fixture", "  dependencies: []", ""].join("\n"),
    );
    writeSource(
      join(work, "src", "App", "Io.rs"),
      [
        "pub fn printLine(s: &str) { println!(\"{s}\"); }",
        "pub fn concatStr(a: &str, b: &str) -> String { format!(\"{a}{b}\") }",
        "",
      ].join("\n"),
    );
    writeSource(
      join(work, "src", "App", "Io.purs"),
      [
        "module App.Io (Effect, Unit(..), printLine, concatStr) where",
        "foreign import data Effect :: Type -> Type",
        "data Unit = Unit",
        "foreign import printLine :: String -> Effect Unit",
        "foreign import concatStr :: String -> String -> String",
        "",
      ].join("\n"),
    );
    writeSource(
      join(work, "src", "App", "Dormant.purs"),
      ['module App.Dormant (label) where', 'label :: String', 'label = "dormant-v1"', ""].join("\n"),
    );
    writeSource(
      join(work, "src", "App", "Main.purs"),
      [
        "module App.Main (main) where",
        "import App.Io (Effect, Unit, printLine)",
        "main :: Effect Unit",
        'main = printLine "base"',
        "",
      ].join("\n"),
    );

    const dOut = join(work, "out-daemon");
    const cOut = join(work, "out-cold");
    const dBin = join(work, "app-daemon");
    const baseFlags = ["--daemon", "--socket", sock, "--dev", "--main", "App.Main", "--output", dOut, "-o", dBin, "-q"];
    const coldFlags = ["--no-daemon", "--dev", "--force", "--main", "App.Main", "--output", cOut, "-q"];

    const b0 = runBin(baseFlags, work);
    assert.equal(b0.status, 0, b0.stdout + b0.stderr);
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "base\n");

    // 1. Import an already-existing pruned dormant module, then edit it.
    writeSource(
      join(work, "src", "App", "Main.purs"),
      [
        "module App.Main (main) where",
        "import App.Io (Effect, Unit, printLine)",
        "import App.Dormant (label)",
        "main :: Effect Unit",
        "main = printLine label",
        "",
      ].join("\n"),
      2,
    );
    const b1 = runBin(baseFlags, work);
    assert.equal(b1.status, 0, b1.stdout + b1.stderr);
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "dormant-v1\n");

    writeSource(
      join(work, "src", "App", "Dormant.purs"),
      ['module App.Dormant (label) where', 'label :: String', 'label = "dormant-v2"', ""].join("\n"),
      4,
    );
    const b2 = runBin(baseFlags, work);
    assert.equal(b2.status, 0, b2.stdout + b2.stderr);
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "dormant-v2\n");

    // 2. Create a brand-new sibling nested directory under src/ (no direct .purs in src/).
    mkdirSync(join(work, "src", "Feature", "Deep"), { recursive: true });
    writeSource(
      join(work, "src", "Feature", "Deep", "Helper.purs"),
      ['module Feature.Deep.Helper (msg) where', 'msg :: String', 'msg = "nested-v1"', ""].join("\n"),
      6,
    );
    writeSource(
      join(work, "src", "App", "Main.purs"),
      [
        "module App.Main (main) where",
        "import App.Io (Effect, Unit, concatStr, printLine)",
        "import App.Dormant (label)",
        "import Feature.Deep.Helper (msg)",
        "main :: Effect Unit",
        'main = printLine (concatStr label (concatStr ":" msg))',
        "",
      ].join("\n"),
      8,
    );
    const b3 = runBin(baseFlags, work);
    assert.equal(b3.status, 0, b3.stdout + b3.stderr);
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "dormant-v2:nested-v1\n");

    writeSource(
      join(work, "src", "Feature", "Deep", "Helper.purs"),
      ['module Feature.Deep.Helper (msg) where', 'msg :: String', 'msg = "nested-v2"', ""].join("\n"),
      10,
    );
    const b4 = runBin(baseFlags, work);
    assert.equal(b4.status, 0, b4.stdout + b4.stderr);
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "dormant-v2:nested-v2\n");

    // 3. Wipe output/ while daemon stays warm and verify byte-exact workspace parity.
    rmSync(dOut, { recursive: true, force: true });
    const bWiped = runBin(baseFlags, work);
    assert.equal(bWiped.status, 0, bWiped.stdout + bWiped.stderr);
    rmSync(cOut, { recursive: true, force: true });
    const cWiped = runBin(coldFlags, work);
    assert.equal(cWiped.status, 0, cWiped.stdout + cWiped.stderr);
    assertWorkspaceParity(dOut, cOut, "wiped output rebuild");
    assert.equal(execFileSync(dBin, { encoding: "utf8" }), "dormant-v2:nested-v2\n");
  } finally {
    runBin(["daemon", "stop", "--socket", sock], work);
    rmSync(work, { recursive: true, force: true });
  }
});
