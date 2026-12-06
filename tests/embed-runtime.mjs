// Verify that embedded runtime files (Runtime.go, Runtime.rs, Version.purs)
// remain byte-synchronized with runtime/perceus_ptr, Microtasks.rs, and package.json.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../", import.meta.url));
const tracked = [
  "src/Purust/Version.purs",
  "src/Purust/Runtime.go",
  "src/Purust/Runtime.rs",
  "src/Purust/RecordFields.rs",
  "src/Purust/RecordFields.go",
  "src/Purust/NativeArrays.rs",
  "src/Purust/NativeArrays.go",
  "src/Purust/ModuleValues.rs",
  "src/Purust/ModuleValues.go",
  "src/Purust/Utf16.rs",
];

test("embed-native-runtime.mjs is idempotent and in sync with canonical sources", () => {
  const before = Object.fromEntries(tracked.map(p => [p, readFileSync(join(root, p), "utf8")]));
  const res = spawnSync(process.execPath, [join(root, "tools/embed-native-runtime.mjs")], {
    cwd: root,
    encoding: "utf8",
  });
  assert.equal(res.status, 0, res.stderr);
  for (const p of tracked) {
    assert.equal(readFileSync(join(root, p), "utf8"), before[p], `${p} drifted from canonical source`);
  }
  const pkg = JSON.parse(readFileSync(join(root, "package.json"), "utf8"));
  assert.ok(before["src/Purust/Version.purs"].includes(`purustVersion = ${JSON.stringify(pkg.version)}`));
  const threadedSrc = readFileSync(join(root, "runtime/perceus_ptr/src/threaded.rs"), "utf8");
  assert.ok(before["src/Purust/Runtime.go"].includes(JSON.stringify(threadedSrc)), "Runtime.go missing latest threaded.rs");
  assert.ok(before["src/Purust/Runtime.rs"].includes(threadedSrc), "Runtime.rs missing latest threaded.rs");
});
