import assert from "node:assert/strict";
import { mkdtempSync, mkdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { collectGeneratedHashes } from "./check-output-identity.mjs";

test("collectGeneratedHashes hashes .rs and Cargo.toml and ignores target/ and Cargo.lock", () => {
  const dir = mkdtempSync(join(tmpdir(), "purust-id-unit-"));
  try {
    mkdirSync(join(dir, "src"));
    mkdirSync(join(dir, "target/release"), { recursive: true });
    writeFileSync(join(dir, "Cargo.toml"), "[package]\nname = \"a\"\n");
    writeFileSync(join(dir, "Cargo.lock"), "lock");
    writeFileSync(join(dir, "src/main.rs"), "fn main() {}\n");
    writeFileSync(join(dir, "target/release/ignored.rs"), "ignored");
    const hashes = collectGeneratedHashes(dir);
    assert.deepEqual(Object.keys(hashes).sort(), ["Cargo.toml", "src/main.rs"]);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
