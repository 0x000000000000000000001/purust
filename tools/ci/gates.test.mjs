import assert from "node:assert/strict";
import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { EXCLUDED_ALL } from "../passing-fixtures.mjs";
import { ALL_CODEGEN_TESTS, ARCH_SENSITIVE_CODEGEN_TESTS, QUICK_LIBRARIES, QUICK_PASSING_FIXTURES } from "./gates.mjs";

const root = fileURLToPath(new URL("../../", import.meta.url));
const manifest = JSON.parse(readFileSync(join(root, "bootstrap-sources.json"), "utf8"));

test("declared CI gate inventories are non-empty and valid", () => {
  assert.ok(ALL_CODEGEN_TESTS.length >= 90, `Expected >= 90 codegen test files, found ${ALL_CODEGEN_TESTS.length}`);
  assert.ok(ARCH_SENSITIVE_CODEGEN_TESTS.length >= 10);
  for (const name of ARCH_SENSITIVE_CODEGEN_TESTS) {
    assert.ok(existsSync(join(root, "tests/codegen", name)), `Missing ${name}`);
    assert.ok(ALL_CODEGEN_TESTS.includes(name));
  }
  assert.ok(QUICK_PASSING_FIXTURES.length >= 10);
  for (const fixture of QUICK_PASSING_FIXTURES) {
    assert.equal(EXCLUDED_ALL.has(fixture), false, `Quick fixture ${fixture} is in EXCLUDED_ALL`);
  }
  assert.ok(QUICK_LIBRARIES.length >= 10);
  for (const lib of QUICK_LIBRARIES) {
    assert.ok(manifest.libraries[lib], `Quick library ${lib} missing from bootstrap-sources.json`);
  }
});
