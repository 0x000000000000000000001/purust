// End-to-end CLI contract test covering both native and JS hosts.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, statSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../", import.meta.url));
const launcher = join(root, "bin/purust");
const pkg = JSON.parse(readFileSync(join(root, "package.json"), "utf8"));

function run(command, args, cwd, env = process.env) {
  const result = spawnSync(command, args, {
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

function generatedFiles(dir, base = dir, out = {}) {
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (entry.name === "target") continue;
    const p = join(dir, entry.name);
    if (entry.isDirectory()) generatedFiles(p, base, out);
    else if (entry.name.endsWith(".rs") || entry.name === "Cargo.toml") {
      out[p.slice(base.length + 1)] = readFileSync(p, "utf8");
    }
  }
  return out;
}

const hosts = [
  { name: "js", env: { ...process.env, PURUST_JS: "1" } },
  ...(existsSync(join(root, "bin/purust-native"))
    ? [{ name: "native", env: { ...process.env, PURUST_JS: "0" } }]
    : []),
];

test("CLI --help and --version match package.json across hosts", () => {
  for (const host of hosts) {
    const help = run(launcher, ["--help"], root, host.env);
    assert.equal(help.status, 0, `${host.name} --help: ${help.stderr}`);
    assert.match(help.stdout, new RegExp(`purust ${pkg.version}`));
    assert.match(help.stdout, /purust init/);
    assert.match(help.stdout, /-o, --bin/);

    for (const flag of ["-v", "-V", "--version"]) {
      const ver = run(launcher, [flag], root, host.env);
      assert.equal(ver.status, 0, `${host.name} ${flag}: ${ver.stderr}`);
      assert.equal(ver.stdout.trim(), `purust ${pkg.version}`);
    }
  }
});

test("CLI rejects conflicting flags and invalid --rewrite-limit", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-cli-err-"));
  try {
    for (const host of hosts) {
      const devRel = run(launcher, ["--dev", "--release"], work, host.env);
      assert.notEqual(devRel.status, 0);
      assert.match(devRel.stderr, /\[purust\] error:.*--dev and --release/);

      const thrConflict = run(launcher, ["--threaded", "--single-threaded"], work, host.env);
      assert.notEqual(thrConflict.status, 0);
      assert.match(thrConflict.stderr, /\[purust\] error:.*--threaded and --single-threaded/);

      const qv = run(launcher, ["--quiet", "--verbose"], work, host.env);
      assert.notEqual(qv.status, 0);
      assert.match(qv.stderr, /\[purust\] error:.*--quiet and --verbose/);

      const badLimit = run(launcher, ["--rewrite-limit", "0"], work, host.env);
      assert.notEqual(badLimit.status, 0);
      assert.match(badLimit.stderr, /\[purust\] error:.*--rewrite-limit/);

      const libBin = run(launcher, ["--lib", "-o", "app"], work, host.env);
      assert.notEqual(libBin.status, 0);
      assert.match(libBin.stderr, /\[purust\] error:.*--lib cannot be used with/);

      const libBuild = run(launcher, ["--lib", "--build"], work, host.env);
      assert.notEqual(libBuild.status, 0);
      assert.match(libBuild.stderr, /\[purust\] error:.*--lib cannot be used with/);

      const badLibName = run(launcher, ["--lib-name", "123bad"], work, host.env);
      assert.notEqual(badLibName.status, 0);
      assert.match(badLibName.stderr, /\[purust\] error:.*--lib-name/);

      const emptyDir = run(launcher, ["--main", "Main"], work, host.env);
      assert.notEqual(emptyDir.status, 0);
      assert.match(emptyDir.stderr, /\[purust\] error:.*purust init/);
    }
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("CLI --lib emits an embeddable thread-safe Rust library crate across types without main() or mimalloc", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-cli-lib-"));
  try {
    const psDir = join(work, "ps");
    const srcDir = join(psDir, "src");
    mkdirSync(srcDir, { recursive: true });
    writeFileSync(join(srcDir, "LibDemo.purs"), [
      "module LibDemo where",
      "",
      "data Color = Red | Green | Blue",
      "data Shape = Circle Number | Rect Number Number",
      "newtype Tag = Tag String",
      "",
      "foreign import addInts :: Int -> Int -> Int",
      "foreign import addNums :: Number -> Number -> Number",
      "foreign import concatStr :: String -> String -> String",
      "foreign import sumRange :: Int -> Int",
      "",
      "isRed :: Color -> Boolean",
      "isRed Red = true",
      "isRed _ = false",
      "",
      "shapeMetric :: Shape -> Number",
      "shapeMetric (Circle r) = addNums r r",
      "shapeMetric (Rect w h) = addNums w h",
      "",
      "unwrapTag :: Tag -> String",
      "unwrapTag (Tag s) = s",
      "",
      "greet :: String -> String",
      "greet who = concatStr \"Hello, \" who",
      "",
    ].join("\n"));
    writeFileSync(join(srcDir, "LibDemo.rs"), [
      "pub fn addInts(a: i64, b: i64) -> i64 { a.wrapping_add(b) }",
      "pub fn addNums(a: f64, b: f64) -> f64 { a + b }",
      "pub fn concatStr(a: &str, b: &str) -> String { format!(\"{a}{b}\") }",
      "pub fn sumRange(n: i64) -> i64 { (0..=n).sum() }",
      "",
    ].join("\n"));

    const primary = hosts[hosts.length - 1];
    const libOut = join(work, "rust-lib");

    // 1. Emit library crate (implies --lib via --lib-name, auto-enables --threaded)
    const genRes = run(
      launcher,
      ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--lib-name", "demo_ps_lib", "--out", libOut],
      psDir,
      primary.env,
    );
    assert.equal(genRes.status, 0, genRes.stdout + genRes.stderr);
    assert.ok(existsSync(join(libOut, "src/lib.rs")), "expected src/lib.rs");
    assert.ok(!existsSync(join(libOut, "src/main.rs")), "src/main.rs must not exist in --lib mode");

    const cargoToml = readFileSync(join(libOut, "Cargo.toml"), "utf8");
    assert.match(cargoToml, /name = "demo_ps_lib"/);
    assert.ok(!cargoToml.includes("mimalloc"), "library Cargo.toml must not depend on mimalloc");
    assert.match(cargoToml, /features = \["threaded"\]/);

    const libRs = readFileSync(join(libOut, "src/lib.rs"), "utf8");
    assert.ok(!libRs.includes("#[global_allocator]"), "library src/lib.rs must not set #[global_allocator]");
    assert.match(libRs, /pub fn purust_init\(\)/);
    assert.match(libRs, /pub fn purust_run</);
    assert.match(libRs, /pub fn purust_run_with_stack</);

    // 2. Link and run from an external multi-threaded Rust host crate
    const hostDir = join(work, "host");
    mkdirSync(join(hostDir, "src"), { recursive: true });
    writeFileSync(join(hostDir, "Cargo.toml"), [
      "[package]",
      "name = \"lib_host\"",
      "version = \"0.1.0\"",
      "edition = \"2021\"",
      "",
      "[dependencies]",
      "demo_ps_lib = { path = \"../rust-lib\" }",
      "",
    ].join("\n"));
    writeFileSync(join(hostDir, "src/main.rs"), [
      "fn main() {",
      "    demo_ps_lib::purust_init();",
      "    demo_ps_lib::purust_init();",
      "    assert_eq!(demo_ps_lib::LibDemo_addInts(20, 22), 42);",
      "    assert!(demo_ps_lib::LibDemo_isRed(demo_ps_lib::Color::Red));",
      "    assert!(!demo_ps_lib::LibDemo_isRed(demo_ps_lib::Color::Green));",
      "    assert_eq!(demo_ps_lib::LibDemo_greet(\"Tauri\".into()).as_str(), \"Hello, Tauri\");",
      "    assert_eq!(demo_ps_lib::LibDemo_unwrapTag(\"v1\".into()).as_str(), \"v1\");",
      "    assert!(demo_ps_lib::LibDemo_addNums(f64::NAN, 1.0).is_nan());",
      "    let nz = demo_ps_lib::LibDemo_addNums(-0.0, -0.0);",
      "    assert!(nz == 0.0 && nz.is_sign_negative());",
      "    assert!(demo_ps_lib::LibDemo_addNums(f64::INFINITY, 1.0).is_infinite());",
      "    let handles: Vec<_> = (0..4).map(|tid| {",
      "        std::thread::spawn(move || {",
      "            demo_ps_lib::purust_run(|| {",
      "                let s = demo_ps_lib::LibDemo_greet(format!(\"W{tid}\").into());",
      "                assert_eq!(s.as_str(), format!(\"Hello, W{tid}\"));",
      "                demo_ps_lib::LibDemo_addInts(tid, 10)",
      "            })",
      "        })",
      "    }).collect();",
      "    let out: Vec<_> = handles.into_iter().map(|h| h.join().unwrap()).collect();",
      "    assert_eq!(out, vec![10, 11, 12, 13]);",
      "    let sum = demo_ps_lib::purust_run_with_stack(4 * 1024 * 1024, || demo_ps_lib::LibDemo_sumRange(100));",
      "    assert_eq!(sum, 5050);",
      "    println!(\"ok\");",
      "}",
      "",
    ].join("\n"));
    const hostRun = run("cargo", ["run", "--quiet", "--manifest-path", join(hostDir, "Cargo.toml")], hostDir);
    assert.equal(hostRun.status, 0, hostRun.stdout + hostRun.stderr);
    assert.equal(hostRun.stdout.trim(), "ok");

    // 3. --lib --single-threaded honors Rc single-threaded mode (no threaded feature, no stack-thread helper)
    const stOut = join(work, "rust-lib-st");
    const stGen = run(
      launcher,
      ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--lib", "--single-threaded", "--out", stOut],
      psDir,
      primary.env,
    );
    assert.equal(stGen.status, 0, stGen.stderr);
    const stCargo = readFileSync(join(stOut, "Cargo.toml"), "utf8");
    assert.ok(!stCargo.includes('features = ["threaded"]'), "--single-threaded should omit threaded feature");
    const stLibRs = readFileSync(join(stOut, "src/lib.rs"), "utf8");
    assert.ok(!stLibRs.includes("purust_run_with_stack"), "--single-threaded should omit thread-spawning helper");

    // 4. Switching the same --out from --lib to executable removes stale src/lib.rs (and vice versa)
    const toExe = run(
      launcher,
      ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--out", libOut],
      psDir,
      primary.env,
    );
    assert.equal(toExe.status, 0, toExe.stderr);
    assert.ok(existsSync(join(libOut, "src/main.rs")), "switching to exe mode must emit src/main.rs");
    assert.ok(!existsSync(join(libOut, "src/lib.rs")), "switching to exe mode must remove stale src/lib.rs");

    const backToLib = run(
      launcher,
      ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--lib", "--lib-name", "demo_ps_lib", "--out", libOut],
      psDir,
      primary.env,
    );
    assert.equal(backToLib.status, 0, backToLib.stderr);
    assert.ok(existsSync(join(libOut, "src/lib.rs")), "switching back to --lib must emit src/lib.rs");
    assert.ok(!existsSync(join(libOut, "src/main.rs")), "switching back to --lib must remove stale src/main.rs");

    // 5. JS vs native parity in --lib mode
    if (hosts.length > 1) {
      const jsLib = join(work, "js-lib");
      const natLib = join(work, "nat-lib");
      const rJs = run(launcher, ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--lib", "--lib-name", "parity_lib", "--out", jsLib], psDir, hosts[0].env);
      assert.equal(rJs.status, 0, rJs.stderr);
      const rNat = run(launcher, ["--sources", "src/LibDemo.purs", "--main", "LibDemo", "--lib", "--lib-name", "parity_lib", "--out", natLib], psDir, hosts[1].env);
      assert.equal(rNat.status, 0, rNat.stderr);
      assert.deepEqual(generatedFiles(jsLib), generatedFiles(natLib), "JS and native hosts must emit identical --lib Rust crates");
    }
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("purust init scaffolds starter project that builds and runs with -o (dev & release) and preserves mtimes", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-cli-init-"));
  try {
    const proj = join(work, "hello-app");
    const primary = hosts[hosts.length - 1];

    // 1. Scaffold starter project
    const initRes = run(launcher, ["init", "hello-app"], work, primary.env);
    assert.equal(initRes.status, 0, initRes.stdout + initRes.stderr);
    for (const f of ["spago.yaml", "src/Main.purs", "src/Main.rs", ".gitignore"]) {
      assert.ok(existsSync(join(proj, f)), `missing ${f}`);
    }

    // 2. Refuse overwrite without --force, allow with --force
    const conflict = run(launcher, ["init", "hello-app"], work, primary.env);
    assert.notEqual(conflict.status, 0);
    assert.match(conflict.stderr, /already exists/);
    const forced = run(launcher, ["init", "hello-app", "--force"], work, primary.env);
    assert.equal(forced.status, 0, forced.stderr);

    // 3. Build executable with --dev -o hello-dev and execute it
    const devBuild = run(launcher, ["--dev", "--main", "Main", "-o", "hello-dev"], proj, primary.env);
    assert.equal(devBuild.status, 0, devBuild.stdout + devBuild.stderr);
    const devExec = run(join(proj, "hello-dev"), [], proj);
    assert.equal(devExec.status, 0, devExec.stderr);
    assert.equal(devExec.stdout.trim(), "Hello from purust, PureScript! fib(10) = 55");

    // 4. Incremental rebuild preserves unchanged generated Rust mtime
    const mainRsPath = join(proj, "output/purust_output/src/main.rs");
    const mtimeBefore = statSync(mainRsPath).mtimeMs;
    const secondRun = run(launcher, ["--dev", "--main", "Main", "-q"], proj, primary.env);
    assert.equal(secondRun.status, 0, secondRun.stderr);
    assert.equal(secondRun.stderr.trim(), "", "quiet mode should suppress progress output");
    const mtimeAfter = statSync(mainRsPath).mtimeMs;
    assert.equal(mtimeAfter, mtimeBefore, "unchanged generated Rust files must preserve mtime");

    // 5. Verbose mode reports phase timings
    const verboseRun = run(launcher, ["--dev", "--main", "Main", "--verbose"], proj, primary.env);
    assert.equal(verboseRun.status, 0, verboseRun.stderr);
    assert.match(verboseRun.stderr, /\[purust\] mu frontend:/);
    assert.match(verboseRun.stderr, /\[purust\] backend total:/);

    // 6. JS vs native generated output parity on the starter project
    if (hosts.length > 1) {
      const jsOut = join(work, "js-out");
      const natOut = join(work, "nat-out");
      const jsGen = run(launcher, ["--main", "Main", "--out", jsOut], proj, hosts[0].env);
      assert.equal(jsGen.status, 0, jsGen.stderr);
      const natGen = run(launcher, ["--main", "Main", "--out", natOut], proj, hosts[1].env);
      assert.equal(natGen.status, 0, natGen.stderr);
      assert.deepEqual(generatedFiles(jsOut), generatedFiles(natOut), "JS and native hosts must emit identical Rust");
    }

    // 7. --build writes <output>/app and executes cleanly in release mode
    const relBuild = run(launcher, ["--release", "--main", "Main", "--build"], proj, primary.env);
    assert.equal(relBuild.status, 0, relBuild.stdout + relBuild.stderr);
    const relExec = run(join(proj, "output/app"), [], proj);
    assert.equal(relExec.status, 0, relExec.stderr);
    assert.equal(relExec.stdout.trim(), "Hello from purust, PureScript! fib(10) = 55");
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("CLI --sources, --strict, --censor-codes, and --json-errors work cleanly", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-cli-diag-"));
  try {
    mkdirSync(join(work, "src"));
    writeFileSync(join(work, "src/Warn.purs"), [
      "module Warn where",
      "f :: Int -> Int",
      "f x =",
      "  let dead = 1",
      "  in x",
      "",
    ].join("\n"));
    const primary = hosts[hosts.length - 1];

    const strictFail = run(launcher, ["--sources", "src/**/*.purs", "--main", "Warn", "--strict"], work, primary.env);
    assert.notEqual(strictFail.status, 0);
    assert.match(strictFail.stderr, /UnusedName|--strict/);

    const censored = run(
      launcher,
      ["--sources", "src/**/*.purs", "--main", "Warn", "--strict", "--censor-codes", "UnusedName"],
      work,
      primary.env,
    );
    assert.equal(censored.status, 0, censored.stderr);

    const jsonDiag = run(
      launcher,
      ["--sources", "src/**/*.purs", "--main", "Warn", "--force", "--json-errors"],
      work,
      primary.env,
    );
    assert.equal(jsonDiag.status, 0, jsonDiag.stderr);
    const parsed = JSON.parse(jsonDiag.stdout.trim());
    assert.deepEqual(parsed.errors, []);
    assert.ok(parsed.warnings.some(w => w.errorCode === "UnusedName"));
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});

test("CLI --locked enforces Cargo.lock and syncs root Cargo.lock without Cargo.toml", () => {
  const work = mkdtempSync(join(tmpdir(), "purust-cli-locked-"));
  try {
    const proj = join(work, "locked-app");
    // Exercise the freshly built JS host (and native host if it advertises --locked).
    const jsEnv = hosts[0].env;
    const initRes = run(launcher, ["init", "locked-app"], work, jsEnv);
    assert.equal(initRes.status, 0, initRes.stdout + initRes.stderr);

    // 1. Without a Cargo.lock, --locked must fail cleanly in Cargo.
    const failLocked = run(
      launcher,
      ["--dev", "--locked", "--main", "Main", "--out", join(proj, "out-missing"), "-o", join(proj, "app-fail")],
      proj,
      jsEnv,
    );
    assert.notEqual(failLocked.status, 0, "expected --locked without Cargo.lock to fail");
    assert.match(failLocked.stderr, /Cargo\.lock|--locked/);

    // 2. Normal build creates out-seed/Cargo.lock; copy it to project root (with NO Cargo.toml).
    const seedRes = run(
      launcher,
      ["--dev", "--main", "Main", "--out", join(proj, "out-seed"), "-o", join(proj, "app-seed")],
      proj,
      jsEnv,
    );
    assert.equal(seedRes.status, 0, seedRes.stdout + seedRes.stderr);
    const seedLock = readFileSync(join(proj, "out-seed/Cargo.lock"), "utf8");
    writeFileSync(join(proj, "Cargo.lock"), seedLock);

    // 3. Fresh --out with --locked syncs root Cargo.lock and succeeds!
    const okLocked = run(
      launcher,
      ["--dev", "--locked", "--main", "Main", "--out", join(proj, "out-locked"), "-o", join(proj, "app-locked")],
      proj,
      jsEnv,
    );
    assert.equal(okLocked.status, 0, okLocked.stdout + okLocked.stderr);
    const execRes = run(join(proj, "app-locked"), [], proj);
    assert.equal(execRes.status, 0, execRes.stderr);
    assert.equal(execRes.stdout.trim(), "Hello from purust, PureScript! fib(10) = 55");
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
});
