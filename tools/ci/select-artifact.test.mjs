import assert from "node:assert/strict";
import { test } from "node:test";
import { selectLatestArtifact } from "./select-artifact.mjs";

test("selectLatestArtifact chooses highest non-expired attempt matching SHA and <= maxAttempt", () => {
  const sha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";
  const artifacts = [
    { name: "candidate-linux-amd64-attempt-1", expired: false, head_sha: sha },
    { name: "candidate-linux-amd64-attempt-2", expired: false, head_sha: sha },
    { name: "candidate-linux-amd64-attempt-3", expired: true, head_sha: sha },
    { name: "candidate-linux-amd64-attempt-4", expired: false, head_sha: sha },
    { name: "candidate-linux-amd64-attempt-2", expired: false, head_sha: "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" },
    { name: "candidate-darwin-arm64-attempt-2", expired: false, head_sha: sha },
  ];
  assert.deepEqual(
    selectLatestArtifact(artifacts, { prefix: "candidate-linux-amd64", sha, maxAttempt: 3 }),
    { attempt: 2, name: "candidate-linux-amd64-attempt-2" },
  );
  assert.deepEqual(
    selectLatestArtifact(artifacts, { prefix: "candidate-linux-amd64", sha, maxAttempt: 4 }),
    { attempt: 4, name: "candidate-linux-amd64-attempt-4" },
  );
  assert.equal(
    selectLatestArtifact(artifacts, { prefix: "candidate-linux-arm64", sha, maxAttempt: 4 }),
    null,
  );
});
