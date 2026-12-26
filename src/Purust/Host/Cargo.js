// Handwritten FFI for Purust.Host.Cargo (Node.js host).
import { spawnSync } from "node:child_process";
import { chmodSync, copyFileSync, existsSync, mkdirSync, renameSync, rmSync } from "node:fs";
import { dirname, join, resolve } from "node:path";

const detectRustcHostTriple = () => {
  const res = spawnSync("rustc", ["-vV"], { encoding: "utf8" });
  if (res.status !== 0 || !res.stdout) return "";
  for (const line of res.stdout.split("\n")) {
    if (line.startsWith("host:")) return line.slice(5).trim();
  }
  return "";
};

export const buildCargoBinary = outDir => binName => release => outputPath => quiet => locked => () => {
  const manifestPath = join(outDir, "Cargo.toml");
  const args = ["build", "--manifest-path", manifestPath, "--bin", binName];
  if (release) args.push("--release");
  if (locked) args.push("--locked");
  if (quiet) args.push("--quiet");

  const env = { ...process.env, RUST_MIN_STACK: process.env.RUST_MIN_STACK || "33554432" };
  const pgoGen = (process.env.PURUST_PGO_GENERATE || "").trim();
  const pgoUse = (process.env.PURUST_PGO_USE || "").trim();
  let targetTriple = "";
  if (pgoGen || pgoUse) {
    targetTriple = detectRustcHostTriple();
    if (targetTriple) args.push("--target", targetTriple);
  }
  if (pgoGen) {
    const flags = [env.RUSTFLAGS, `-Cprofile-generate=${resolve(pgoGen)}`];
    const hasLtoOverride = /(?:^|\s)-C\s*lto(?:=|\s|$)/.test(env.RUSTFLAGS || "");
    if (
      targetTriple &&
      (process.env.PURUST_RELEASE_LTO || "").trim() === "fat" &&
      (process.env.PURUST_PGO_GEN_LTO || "").trim() !== "fat" &&
      !hasLtoOverride
    ) {
      flags.push("-Clto=thin");
    }
    env.RUSTFLAGS = flags.filter(Boolean).join(" ");
    if (process.platform === "darwin") {
      env.CFLAGS = [env.CFLAGS, "-fno-profile-generate"].filter(Boolean).join(" ");
    }
  } else if (pgoUse) {
    env.RUSTFLAGS = [env.RUSTFLAGS, `-Cprofile-use=${resolve(pgoUse)}`, "-Cllvm-args=-pgo-warn-missing-function"].filter(Boolean).join(" ");
    if (process.platform === "darwin") {
      env.CFLAGS = [env.CFLAGS, "-fno-profile-use"].filter(Boolean).join(" ");
    }
  }
  const releaseStrip = (process.env.PURUST_RELEASE_STRIP || "").trim();
  if (release && !pgoGen && (releaseStrip === "symbols" || releaseStrip === "debuginfo" || releaseStrip === "none")) {
    const hasStrip = /(?:^|\s)-C\s*strip(?:=|\s|$)/.test(env.RUSTFLAGS || "");
    if (!hasStrip) {
      env.RUSTFLAGS = [env.RUSTFLAGS, `-Cstrip=${releaseStrip}`].filter(Boolean).join(" ");
    }
  }

  const result = spawnSync("cargo", args, {
    encoding: "utf8",
    stdio: quiet ? ["ignore", "pipe", "pipe"] : ["ignore", "inherit", "pipe"],
    maxBuffer: 32 * 1024 * 1024,
    env,
  });
  if (result.error) {
    return `failed to execute cargo: ${result.error.message}`;
  }
  if (result.status !== 0) {
    const detail = (result.stderr || result.stdout || "").trim();
    return detail ? `cargo build failed:\n${detail}` : `cargo build exited with status ${result.status}`;
  }
  if (pgoUse && !quiet) {
    const missing = (result.stderr || "").split("\n").filter(l => l.includes("no profile data available"));
    process.stderr.write(`[purust] pgo: ${missing.length} missing-function warnings\n`);
    for (const line of missing.slice(0, 5)) {
      process.stderr.write(`[purust] pgo: ${line.trim()}\n`);
    }
  }

  const profileDir = release ? "release" : "debug";
  const targetDir = process.env.CARGO_TARGET_DIR
    ? resolve(process.env.CARGO_TARGET_DIR)
    : join(outDir, "target");
  const exeSuffix = process.platform === "win32" ? ".exe" : "";
  const builtPath = targetTriple
    ? join(targetDir, targetTriple, profileDir, binName + exeSuffix)
    : join(targetDir, profileDir, binName + exeSuffix);
  if (!existsSync(builtPath)) {
    return `cargo succeeded but expected binary was not found at ${builtPath}`;
  }

  const dest = resolve(outputPath);
  const parent = dirname(dest);
  try {
    mkdirSync(parent, { recursive: true });
    const tmpDest = join(parent, `.purust-bin-${process.pid}-${Date.now()}`);
    copyFileSync(builtPath, tmpDest);
    chmodSync(tmpDest, 0o755);
    renameSync(tmpDest, dest);
    return "";
  } catch (err) {
    return `failed to install executable at ${outputPath}: ${err.message}`;
  }
};
