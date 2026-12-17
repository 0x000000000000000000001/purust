// Test the bin/purust launcher script in isolation using stub hosts.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { copyFileSync, mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { delimiter, join } from "node:path";
import { test } from "node:test";

function createFixture(t, { withNative = true } = {}) {
  const root = realpathSync(mkdtempSync(join(tmpdir(), "purust-launcher-")));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const bin = join(root, "bin");
  const tools = join(root, "tools");
  mkdirSync(bin);
  mkdirSync(tools);
  copyFileSync(new URL("../bin/purust", import.meta.url), join(bin, "purust"));
  const stub = host =>
    `#!${process.execPath}\nconsole.log(JSON.stringify({host:${JSON.stringify(host)},args:process.argv.slice(2)}));\nprocess.exit(Number(process.env.TEST_EXIT ?? 0));\n`;
  if (withNative) writeFileSync(join(bin, "purust-native"), stub("native"), { mode: 0o755 });
  writeFileSync(join(tools, "node"), stub("js"), { mode: 0o755 });
  writeFileSync(join(bin, "purust.js"), "// stub\n");
  const baseEnv = { ...process.env, PATH: tools + delimiter + process.env.PATH };
  delete baseEnv.PURUST_JS;
  delete baseEnv.PURUST_NATIVE;
  return {
    root,
    bin,
    run(extraEnv = {}, args = ["--main", "Main", "arg with spaces"], entry = join(bin, "purust")) {
      const result = spawnSync("/bin/bash", [entry, ...args], {
        cwd: root,
        env: { ...baseEnv, ...extraEnv },
        encoding: "utf8",
        timeout: 10_000,
      });
      assert.ifError(result.error);
      return { ...result, value: result.stdout ? JSON.parse(result.stdout) : null };
    },
  };
}

test("launcher selects native by default and JS when PURUST_JS=1, preserving spaced args", t => {
  const f = createFixture(t, { withNative: true });
  const nat = f.run();
  assert.equal(nat.status, 0, nat.stderr);
  assert.equal(nat.value.host, "native");
  assert.deepEqual(nat.value.args, ["--main", "Main", "arg with spaces"]);

  const js = f.run({ PURUST_JS: "1" });
  assert.equal(js.status, 0, js.stderr);
  assert.equal(js.value.host, "js");
  assert.deepEqual(js.value.args, [
    "--expose-gc",
    "--stack-size=65536",
    "--max-old-space-size=16384",
    join(f.bin, "purust.js"),
    "--main",
    "Main",
    "arg with spaces",
  ]);
});

test("launcher falls back to JS with a notice when purust-native is absent", t => {
  const f = createFixture(t, { withNative: false });
  const res = f.run();
  assert.equal(res.status, 0, res.stderr);
  assert.equal(res.value.host, "js");
  assert.match(res.stderr, /Native compiler not found; using the JavaScript host/);
});

test("launcher resolves symlinks and forwards exit status", t => {
  const f = createFixture(t, { withNative: true });
  const link = join(f.root, "purust-link");
  symlinkSync(join(f.bin, "purust"), link);
  const res = f.run({ TEST_EXIT: "23" }, ["--version"], link);
  assert.equal(res.status, 23);
  assert.equal(res.value.host, "native");
  assert.deepEqual(res.value.args, ["--version"]);
});

test("launcher honors PURUST_NATIVE override", t => {
  const f = createFixture(t, { withNative: false });
  const custom = join(f.root, "custom-purust");
  writeFileSync(
    custom,
    `#!${process.execPath}\nconsole.log(JSON.stringify({host:"custom",args:process.argv.slice(2)}));\n`,
    { mode: 0o755 },
  );
  const res = f.run({ PURUST_NATIVE: custom }, ["--version"]);
  assert.equal(res.status, 0, res.stderr);
  assert.equal(res.value.host, "custom");
  assert.deepEqual(res.value.args, ["--version"]);
});
