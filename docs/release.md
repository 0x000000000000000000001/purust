# Release process

This page defines how official `purust` releases are pre-qualified, tagged,
attested, reviewed, and published through [`.github/workflows/ci.yml`](../.github/workflows/ci.yml)
and [`.github/workflows/publish.yml`](../.github/workflows/publish.yml). For the
short step-by-step checklist, see [Publish a purust release](release-quickstart.md).

## Release architecture

Publication is split across two workflows so no tag push can publish unreviewed
artifacts:

1. **Qualification and draft creation (`.github/workflows/ci.yml`)**: runs on
   `push`, `pull_request`, `workflow_dispatch`, and `v*` tags.
   - **Quick mode** (PRs and normal branch pushes): runs `plan` (conventions,
     docs sync, links/module-map, README charts, CI/release tool unit tests,
     and docs-only scope classification), `build-js` (deterministic
     `bin/purust.js`), `build` (`linux-amd64`), `arch-linux-arm64` (native
     ARM64 runtime, architecture-sensitive codegen, and smoke), and
     `benchmark-guard` (3-layer `polypurs` guardrails + best-effort
     same-runner A/B comparison against `main` on PRs).
   - **Full / tag mode** (`v*` tags or `workflow_dispatch` with `full=true`):
     runs across all three release platforms (`linux-amd64`, `linux-arm64`,
     `darwin-arm64`), executing:
     - self-hosted native compiler bootstrap with Stage 1 / Stage 2
       byte-identical fixed-point verification (`tools/build-native.sh --self-host`),
     - full core quality gates (`tools/release/release-quality.mjs --full --phase core`),
     - 4 sharded upstream PureScript passing fixture runs per platform
       (309 active fixtures via embedded `mu` in both `--dev` and Release profiles),
     - 4 sharded sibling `purust-*` library runs per platform (all 57 pinned
       libraries with before/after git pin verification),
     - deterministic release packaging (`tools/release/release-prepare.mjs`):
       npm tarball (`purust-X.Y.Z.tgz`), verified ELF/Mach-O native binary,
       CycloneDX 1.6 SBOM, lockfile copies, build metadata, release notes, and
       `SHA256SUMS`,
     - offline packaged smoke tests across both JavaScript and native hosts
       (`tools/release/release-smoke.mjs --package ... --native ... --hosts javascript,native --require-examples`),
     - quality report merging (`tools/release/release-quality-report.mjs`) and
       GitHub OIDC build provenance + SBOM signing (`actions/attest@v4`) with
       portable `.sigstore.json` bundles,
     - cross-platform byte-identity check (`cmp`) proving all three builders
       produced the exact same `purust-X.Y.Z.tgz`,
     - idempotent draft GitHub release creation (`tools/ci/release-draft.mjs`).
2. **Reviewed publication (`.github/workflows/publish.yml`)**: dispatched
   manually by a maintainer from the reviewed tag after inspecting the draft
   release and quality evidence.

## Pre-release checklist

1. **Bump version in `package.json` and `package-lock.json`**:
   ```bash
   npm version X.Y.Z --no-git-tag-version
   ```
   The `version` hook runs `npm run docs:sync` and updates `README.md`,
   `docs/quickstart.md`, `docs/libraries.md`, `docs/migration.md`,
   `docs/publication-scope.md`, and `install.sh`.
2. **Update `CHANGELOG.md` and `docs/quality.md`**:
   - Add a `## [X.Y.Z] - YYYY-MM-DD` section to [`CHANGELOG.md`](../CHANGELOG.md).
   - Record dated qualification results in [`docs/quality.md`](quality.md).
3. **Verify pinned inputs in `bootstrap-sources.json`**:
   Ensure `frontend` (`mu`), `optimizer` (`purescript-backend-optimizer`),
   `compiler` (`purescript`), `benchmark.polypurs`, and all 57 `libraries` point
   to pushed commits.
4. **Rebuild both hosts and run local verification**:
   ```bash
   npm run build
   bash tools/build-native.sh --self-host
   npm run check
   npm run test:all
   npm run check:identity -- --require-examples
   npm run check:bench-guard
   ```
5. **Pre-qualify `main` on all three platforms before tagging**:
   ```bash
   gh workflow run ci.yml --ref main -f full=true
   ```

## Tagging and draft review

Push a signed annotated semver tag `vX.Y.Z` (or `vX.Y.Z-rc.N`):

```bash
git tag -s v1.0.0 -m "purust 1.0.0"
git verify-tag v1.0.0
git push origin v1.0.0
```

CI enforces that:

- the tag is annotated and GitHub-verified,
- `package.json`, both version fields in `package-lock.json`, and the
  `## [X.Y.Z]` heading in `CHANGELOG.md` match the tag,
- the source tree stays clean throughout the build and quality gates,
- all three platform builders produce byte-identical `purust-X.Y.Z.tgz`.

## Publishing the reviewed candidate

After reviewing the draft release, dispatch publication from the exact tag:

```bash
gh workflow run publish.yml --ref v1.0.0 -f tag=v1.0.0
```

`publish.yml` verifies:

1. tag format, annotated tag identity, and `package.json` / `package-lock.json`
   version alignment,
2. GitHub OIDC build provenance attestations (`gh attestation verify` against
   `.github/workflows/ci.yml`, `--deny-self-hosted-runners`) and `SHA256SUMS`
   for all three platforms,
3. existing npm dist-tags (archived for recovery),
4. `npm publish --provenance --access public --ignore-scripts` (`latest` for
   stable versions, `next` for `-rc.N`),
5. post-publish download via `npm pack purust@X.Y.Z`, byte-for-byte `cmp`
   against the reviewed draft tarball, and a full offline `release-smoke.mjs`
   run across both JavaScript and native hosts,
6. finally `gh release edit vX.Y.Z --draft=false`.

## Targeted retries and recovery

- **Transient CI job failure on a tag**: re-run only the failed jobs in GitHub
  Actions. `tools/ci/select-artifact.mjs` selects the highest non-expired
  attempt matching the exact commit SHA (`attempt <= GITHUB_RUN_ATTEMPT`), so
  `finalize` and `draft-release` reuse successful sibling artifacts cleanly.
- **Publication failed after npm accepted the tarball**: npm versions are
  immutable. Inspect the uploaded `publication-vX.Y.Z` evidence artifact, then
  re-run `publish.yml` with `-f already_published=true` to verify the existing
  npm package without republishing and finish publishing the GitHub release.
- **Never move or force-push a published tag**: cut a new patch or `-rc.N`
  version instead.
