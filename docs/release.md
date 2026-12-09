# Release process

This page documents how official `purust` releases are qualified, tagged, and
published through `.github/workflows/release.yml`.

## Pre-release checklist

1. **Bump version in `package.json`** (for example `"version": "1.0.0"`).
2. **Synchronize versioned docs & installer**:
   ```bash
   npm run sync:docs
   ```
   This updates `README.md` (`<!-- purust:install:start/end -->`),
   `docs/publication-scope.md`, and `install.sh`.
3. **Update `CHANGELOG.md` and `docs/quality.md`**:
   - Move `[Unreleased]` entries under `## [X.Y.Z] - YYYY-MM-DD`.
   - Record the dated qualification results in `docs/quality.md`.
4. **Verify pinned inputs in `bootstrap-sources.json`**:
   Ensure `frontend` (`mu`), `optimizer` (`purescript-backend-optimizer`),
   `nativeHost.gopurs`, `benchmark.altbak`, and `libraries` point to clean,
   pushed commits.
5. **Rebuild both hosts and run full local verification**:
   ```bash
   npm run build
   npm run build:native
   npm run check
   npm run test:all
   npm run test:smoke -- --bin bin/purust-native --require-examples
   npm run test:bench-guard -- --bin bin/purust-native
   ```

## Tagging and automated build

Push an annotated semver tag `vX.Y.Z` (or `vX.Y.Z-rc.N`):

```bash
git tag -a v1.0.0 -m "purust v1.0.0"
git push origin v1.0.0
```

`.github/workflows/release.yml` automatically:

1. Verifies the tag matches `package.json`, `sync-docs.mjs --check`, and
   `check-conventions.mjs`.
2. Builds standalone native binaries for `linux-amd64`, `linux-arm64`, and
   `darwin-arm64` via `tools/build-native.sh`.
3. Generates per-target `purust-X.Y.Z-<target>-SHA256SUMS` checksum files.
4. Smoke-tests every built binary with `tools/release-smoke.mjs` (covering
   `--version`, `--help`, `purust init` in `--dev` and `--threaded`,
   `examples/hello-world`, and `examples/hello-ffi`).
5. Attests build provenance via `actions/attest-build-provenance`.
6. Creates a **draft GitHub Release** attaching all binaries and `SHA256SUMS`.

Review the draft release notes, verify `install.sh` against the published
assets, and publish the release.
