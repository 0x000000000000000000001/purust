import assert from "node:assert/strict";
import { test } from "node:test";
import { buildMatrix, docsOnly, fullShardMatrix, parseChanges, platforms, validateTagVersion } from "./policy.mjs";

const sha = "a".repeat(40);
const row = (modeA, modeB, status, path) => `:${modeA} ${modeB} ${sha} ${sha} ${status}\0${path}\0`;

test("docsOnly accepts regular Markdown docs and rejects code, assets, symlinks, and parent paths", () => {
  assert.equal(docsOnly([]), false);
  assert.equal(
    docsOnly([
      { path: "README.md", oldMode: "100644", newMode: "100644" },
      { path: "docs/quickstart.md", oldMode: "000000", newMode: "100644" },
      { path: "docs/internals/module-map.md", oldMode: "100644", newMode: "100644" },
    ]),
    true,
  );
  assert.equal(docsOnly([{ path: "src/Main.purs", oldMode: "100644", newMode: "100644" }]), false);
  assert.equal(docsOnly([{ path: "docs/assets/bench.svg", oldMode: "100644", newMode: "100644" }]), false);
  assert.equal(docsOnly([{ path: "docs/foo.md", oldMode: "100644", newMode: "120000" }]), false);
  assert.equal(docsOnly([{ path: "docs/../README.md", oldMode: "100644", newMode: "100644" }]), false);
});

test("parseChanges parses raw NUL-delimited git diffs and rejects malformed entries", () => {
  assert.deepEqual(parseChanges(""), []);
  assert.deepEqual(parseChanges(row("100644", "100644", "M", "README.md")), [
    { path: "README.md", oldMode: "100644", newMode: "100644" },
  ]);
  assert.throws(() => parseChanges("bad-format"), /Incomplete|Unsupported/);
});

test("buildMatrix selects 1 platform on quick PR/push, skips docs-only, and selects all 3 platforms on tags/full", () => {
  const docsChange = [{ path: "docs/cli.md", oldMode: "100644", newMode: "100644" }];
  const codeChange = [{ path: "src/Main.purs", oldMode: "100644", newMode: "100644" }];

  const skipped = buildMatrix({ eventName: "pull_request", ref: "refs/pull/1/merge", full: false, changes: docsChange });
  assert.equal(skipped.build, false);
  assert.equal(skipped.full, false);

  const quick = buildMatrix({ eventName: "pull_request", ref: "refs/pull/1/merge", full: false, changes: codeChange });
  assert.equal(quick.build, true);
  assert.equal(quick.full, false);
  assert.deepEqual(quick.matrix.include, [platforms[0]]);

  const tagged = buildMatrix({ eventName: "push", ref: "refs/tags/v1.0.0", full: false, changes: docsChange });
  assert.equal(tagged.build, true);
  assert.equal(tagged.full, true);
  assert.deepEqual(tagged.matrix.include, [...platforms]);

  const manualFull = buildMatrix({ eventName: "workflow_dispatch", ref: "refs/heads/main", full: true, changes: docsChange });
  assert.equal(manualFull.build, true);
  assert.equal(manualFull.full, true);
  assert.equal(fullShardMatrix.include.length, 12);
});

test("validateTagVersion enforces semver, lockfile parity, and CHANGELOG heading", () => {
  const pkg = { version: "1.0.0" };
  const lock = { version: "1.0.0", packages: { "": { version: "1.0.0" } } };
  const log = "# Changelog\n\n## [1.0.0] - 2026-12-17\n";
  assert.doesNotThrow(() => validateTagVersion("refs/tags/v1.0.0", pkg, lock, log));
  assert.throws(() => validateTagVersion("refs/tags/v1.0.1", pkg, lock, log), /does not match/);
  assert.throws(
    () => validateTagVersion("refs/tags/v1.0.0", pkg, { version: "0.1.0", packages: { "": { version: "1.0.0" } } }, log),
    /differ/,
  );
  assert.throws(() => validateTagVersion("refs/tags/v1.0.0", pkg, lock, "# Changelog\n## [Unreleased]\n"), /Missing final changelog/);
});
