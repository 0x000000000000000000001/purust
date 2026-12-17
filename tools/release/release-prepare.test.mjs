import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { renderNpmReadme, verifyNativeBinaryTarget } from "./release-prepare.mjs";
import { withSbomSerialNumber } from "./release-sbom.mjs";

test("withSbomSerialNumber is deterministic and changes when inventory changes", () => {
  const a = withSbomSerialNumber({ bomFormat: "CycloneDX", components: [{ name: "a", version: "1.0.0" }] });
  const b = withSbomSerialNumber({ bomFormat: "CycloneDX", components: [{ name: "a", version: "1.0.0" }] });
  const c = withSbomSerialNumber({ bomFormat: "CycloneDX", components: [{ name: "a", version: "1.0.1" }] });
  assert.match(a.serialNumber, /^urn:uuid:[0-9a-f]{8}-[0-9a-f]{4}-5[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/);
  assert.equal(a.serialNumber, b.serialNumber);
  assert.notEqual(a.serialNumber, c.serialNumber);
});

test("renderNpmReadme pins version and GitHub tag links", () => {
  const rel = renderNpmReadme("1.0.0", { preview: false });
  assert.match(rel, /PURUST_VERSION=1\.0\.0/);
  assert.match(rel, /purust@1\.0\.0/);
  assert.match(rel, /\/blob\/v1\.0\.0\/docs\/quickstart\.md/);
  const prev = renderNpmReadme("1.0.0", { preview: true });
  assert.match(prev, /\/blob\/main\/docs\/quickstart\.md/);
});

test("verifyNativeBinaryTarget validates ELF and Mach-O headers accurately", () => {
  const dir = mkdtempSync(join(tmpdir(), "purust-bin-hdr-"));
  try {
    const elfAmd64 = Buffer.alloc(24);
    elfAmd64.set([0x7f, 0x45, 0x4c, 0x46, 2, 1], 0);
    elfAmd64.writeUInt16LE(62, 18);
    const p1 = join(dir, "elf-amd64");
    writeFileSync(p1, elfAmd64);
    assert.equal(verifyNativeBinaryTarget(p1, "linux-amd64"), "elf64-x86_64");
    assert.throws(() => verifyNativeBinaryTarget(p1, "linux-arm64"), /Expected ELF aarch64/);

    const elfArm64 = Buffer.alloc(24);
    elfArm64.set([0x7f, 0x45, 0x4c, 0x46, 2, 1], 0);
    elfArm64.writeUInt16LE(183, 18);
    const p2 = join(dir, "elf-arm64");
    writeFileSync(p2, elfArm64);
    assert.equal(verifyNativeBinaryTarget(p2, "linux-arm64"), "elf64-aarch64");

    const machoArm64 = Buffer.alloc(24);
    machoArm64.writeUInt32LE(0xfeedfacf, 0);
    machoArm64.writeUInt32LE(0x0100000c, 4);
    const p3 = join(dir, "macho-arm64");
    writeFileSync(p3, machoArm64);
    assert.equal(verifyNativeBinaryTarget(p3, "darwin-arm64"), "macho64-arm64");
    assert.throws(() => verifyNativeBinaryTarget(p3, "linux-amd64"), /Expected 64-bit ELF/);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
