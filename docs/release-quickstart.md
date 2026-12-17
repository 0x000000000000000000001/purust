# Publish a purust release

Use this guide to publish a new `purust` version. Run the commands from the
repository root in a single shell so the version variable stays set. The
[full release procedure](release.md) defines the qualification requirements,
provenance guarantees, and recovery paths.

The sequence is: prepare and merge the release changes, pre-qualify across all
three platforms before tagging a stable version, push a signed tag, review the
successful CI draft, then dispatch publication.

Before starting, make sure you have a Git signing key recognized by GitHub,
maintainer access through the GitHub CLI (`gh`), Node.js 22+, and Rust 1.85+.
The tag creates a CI draft candidate; publication is a separate reviewed step.

## 1. Prepare the version

Start with a clean working tree on your release preparation branch. Choose an
unused version: `X.Y.Z` for a final release or `X.Y.Z-rc.N` for a candidate.

```bash
git status --short
release_version=X.Y.Z
npm version "$release_version" --no-git-tag-version
```

If `git status --short` lists changes, finish or set aside that work before
running `npm version`. The version command updates `package.json` and
`package-lock.json`, and its hook synchronizes and stages the marked
documentation blocks. It does not create a release tag.

Add a `## [VERSION]` section to [CHANGELOG.md](../CHANGELOG.md) describing the
changes, pinned `mu`/PBO/library revisions, compatibility notes, and
qualification evidence. Confirm that `bootstrap-sources.json` and lockfiles
select the exact `mu`, `purescript-backend-optimizer`, and `purust-*` revisions
intended for distribution.

If you changed source pins, run `npm run docs:sync`, then review and check:

```bash
git diff HEAD
npm run check
```

## 2. Review and merge the release changes

Commit the reviewed version, lockfile, changelog, synchronized docs, and any
intended source updates. Push and merge those changes into `main` through the
normal review flow and resolve any failing checks before continuing.

Confirm that `.github/workflows/publish.yml` is present on `main` (GitHub
requires a workflow file on the default branch even when dispatching from a
tag).

## 3. Pre-qualify across all three platforms

Never create a stable `vX.Y.Z` tag cold. Quick branch CI covers Linux amd64 and
a targeted Linux arm64 architecture check, but does not run the full sharded
upstream fixture suite, all 57 library suites, or macOS arm64. Before tagging
any stable `vX.Y.Z`, pre-qualify `main` across all three platforms until every
job passes green:

```bash
gh workflow run ci.yml --ref main -f full=true
```

Wait for the full 3-platform run (`linux-amd64`, `linux-arm64`, `darwin-arm64`)
to succeed. If any check fails, merge the fix to `main` and re-run full
qualification (or qualify a signed `-rc.N` tag) before tagging `vX.Y.Z`.

## 4. Push the signed release tag

Update local `main`, confirm `package.json` matches `$release_version` and the
tree is clean, then create and push an annotated signed tag:

```bash
git switch main
git pull --ff-only
git status --short
node -p 'JSON.parse(require("fs").readFileSync("package.json", "utf8")).version'
git tag -s "v$release_version" -m "purust $release_version"
git verify-tag "v$release_version"
git push origin "v$release_version"
```

CI verifies that the tag is annotated and GitHub-verified, and that the tag,
`package.json`, both `package-lock.json` version fields, and `CHANGELOG.md`
heading all agree. Never move a published tag.

## 5. Wait for qualification and review the draft

The tag triggers [CI](../.github/workflows/ci.yml) across `linux-amd64`,
`linux-arm64`, and `darwin-arm64`:

- self-hosted native compiler bootstrap with Stage 1 / Stage 2 byte-identical
  fixed-point verification (`tools/build-native.sh --self-host`),
- full core compiler, runtime (Rc + Arc), codegen, CLI, launcher, and install
  gates (`release-quality.mjs --full --phase core`),
- all 4 sharded upstream PureScript passing fixture runs (embedded `mu`,
  `--dev` + Release),
- all 4 sharded sibling `purust-*` library suites (57 pinned packages),
- deterministic `purust-X.Y.Z.tgz` byte-identity check across all three
  platforms,
- CycloneDX 1.6 SBOM generation and GitHub OIDC build provenance + SBOM
  attestations (`actions/attest@v4`),
- idempotent draft GitHub release creation (`tools/ci/release-draft.mjs`).

Review the draft release, inspect the quality summary and `benchmark-guard`
artifact, and confirm `docs/quality.md` matches the qualified candidate.

## 6. Publish the reviewed artifacts

Ensure npm Trusted Publishing is configured for this repository and
`.github/workflows/publish.yml`, and authenticate `gh` as a maintainer. Then
dispatch publication from the reviewed tag:

```bash
git switch --detach "v$release_version"
gh workflow run publish.yml --ref "v$release_version" -f tag="v$release_version"
```

Both `--ref` and `tag` must name the reviewed tag. The
[publication workflow](../.github/workflows/publish.yml) downloads the draft,
verifies every target's GitHub OIDC attestation and `SHA256SUMS`, publishes the
reviewed tarball to npm (`latest` for stable, `next` for `-rc.N`) with
`--provenance`, downloads the published tarball from the npm registry and
asserts byte-for-byte identity (`cmp`), repeats the offline smoke suite against
the published tarball and native binary, and finally publishes the GitHub
release (`--draft=false`).

Return to your working branch afterwards with `git switch <branch>`.

## Candidates and recovery

- Release candidates (`vX.Y.Z-rc.N`) go through the exact same full 3-platform
  qualification as stable releases and publish to the npm `next` dist-tag.
- If a tag CI run fails due to a transient runner error, rerun only the failed
  jobs; finalization selects the latest valid candidate attempt cleanly.
- If publication fails after npm accepted the version, inspect the uploaded
  publication evidence artifact and re-run `publish.yml` with
  `-f already_published=true` to verify the existing npm artifact and finish
  publishing the GitHub release without republishing to npm. Never move or
  delete a published tag.
