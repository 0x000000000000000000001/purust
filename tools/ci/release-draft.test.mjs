import assert from "node:assert/strict";
import { test } from "node:test";
import { planDraft, reconcileDraft, releaseVersion } from "./release-draft.mjs";

const digestA = "sha256:" + "a".repeat(64);
const digestB = "sha256:" + "b".repeat(64);

test("releaseVersion parses stable and rc tags", () => {
  assert.deepEqual(releaseVersion("v1.0.0"), { version: "1.0.0", prerelease: false });
  assert.deepEqual(releaseVersion("v1.0.0-rc.2"), { version: "1.0.0-rc.2", prerelease: true });
  assert.throws(() => releaseVersion("1.0.0"));
  assert.throws(() => releaseVersion("v1.0.0-alpha.1"));
});

test("planDraft rejects published releases, mismatched versions, and digest drift", () => {
  const assets = [
    { name: "purust-1.0.0.tgz", size: 100, digest: digestA },
    { name: "purust-1.0.0-linux-amd64", size: 200, digest: digestB },
  ];
  assert.deepEqual(planDraft({ tag: "v1.0.0", assets, release: null }), {
    create: true,
    upload: assets,
    verify: [],
  });
  assert.throws(
    () =>
      planDraft({
        tag: "v1.0.0",
        assets,
        release: { id: 1, tag_name: "v1.0.0", draft: false, published_at: "2026-12-17T00:00:00Z", prerelease: false, assets: [] },
      }),
    /Published releases cannot be modified/,
  );
  assert.throws(
    () =>
      planDraft({
        tag: "v1.0.0",
        assets: [{ name: "purust-1.0.1.tgz", size: 100, digest: digestA }],
        release: null,
      }),
    /belongs to another release/,
  );
  assert.throws(
    () =>
      planDraft({
        tag: "v1.0.0",
        assets,
        release: {
          id: 7,
          tag_name: "v1.0.0",
          draft: true,
          published_at: null,
          prerelease: false,
          assets: [{ id: 10, name: "purust-1.0.0.tgz", state: "uploaded", size: 100, digest: digestB }],
        },
      }),
    /digest differs/,
  );
});

test("reconcileDraft creates a new draft and resumes partial uploads idempotently", async () => {
  const assets = [
    { name: "purust-1.0.0.tgz", size: 100, digest: digestA },
    { name: "purust-1.0.0-linux-amd64", size: 200, digest: digestB },
  ];
  let state = null;
  let uploaded = [];
  const io = {
    getRelease: async () => (state ? structuredClone(state) : null),
    create: async (tag) => {
      state = { id: 42, tag_name: tag, draft: true, published_at: null, prerelease: false, assets: [] };
    },
    upload: async (_id, list) => {
      for (const a of list) {
        uploaded.push(a.name);
        state.assets.push({ id: 100 + state.assets.length, name: a.name, state: "uploaded", size: a.size, digest: a.digest });
      }
    },
    digest: async () => {
      throw new Error("unexpected download verify");
    },
  };
  const first = await reconcileDraft({ tag: "v1.0.0", assets, notes: "notes.md", io });
  assert.equal(first.status, "draft-verified");
  assert.deepEqual(uploaded, ["purust-1.0.0.tgz", "purust-1.0.0-linux-amd64"]);

  uploaded = [];
  const second = await reconcileDraft({ tag: "v1.0.0", assets, notes: "notes.md", io });
  assert.equal(second.status, "draft-verified");
  assert.deepEqual(uploaded, []);
});
