# Nix installation and development

> [!NOTE]
> **Nix is optional for application developers.** The standalone `purust`
> native binary already embeds the `mu` PureScript frontend and PBO optimizer;
> see the [Quickstart](quickstart.md) to install it in one command with only
> Rust and Cargo required. Use this flake when you want a reproducible Nix
> package or a pinned Rust + Spago + PureScript LSP development shell.

The flake exposes `packages`, `apps`, `devShells`, `checks`, and `formatter`
for `x86_64-linux`, `aarch64-linux`, and `aarch64-darwin`. All inputs are
locked in `flake.lock`, and every local compiler dependency (`mu`,
`purescript-backend-optimizer`, `purust-st`, `purust-unsafe-coerce`,
`purust-assert`) is asserted at evaluation time against
[`bootstrap-sources.json`](../bootstrap-sources.json).

**Zero `purs-tast` / zero GHC build.** Because `purust` compiles PureScript
applications autonomously through its embedded `mu` micro-compiler, this flake
does not build or depend on a forked Haskell `purs-tast` compiler. Every tool
in the flake comes from prebuilt binaries in `nixpkgs` and
`purescript-overlay`.

| You need... | Command |
| --- | --- |
| Build the `purust` package | `nix build` |
| Run `purust` directly without installing | `nix run . -- --version` |
| Ready-to-use shell for a PureScript-to-Rust app | `nix develop .#application` |
| Full compiler contributor shell (Rust + Spago + LSP + Node) | `nix develop` |
| Run the offline Nix smoke and end-to-end Rust checks | `nix flake check -L` |
| Legacy non-flake shell (`nix-shell`) | `nix-shell` |

## Build or run `purust`

From a checkout (or pinned flake URL):

```bash
nix build
./result/bin/purust --version
```

Or run directly:

```bash
nix run github:0x000000000000000000001/purust -- --help
```

`packages.default` (`packages.purust`) builds the deterministic JavaScript host
(`bin/purust.js`) offline from `spago.lock` using `mkSpagoDerivation`, stock
prebuilt `purs` `0.15.16`, `spago` `1.0.3`, and `esbuild`, and wraps it with
Node.js 24. Because `purust` invokes `cargo` / `rustc` when building generated
Rust workspaces, pair `packages.default` with your Rust toolchain (or use one
of the shells below).

For the standalone self-hosted native binary (with zero Node.js runtime), see
[Bootstrap](bootstrap.md) or the [Quickstart](quickstart.md).

## Development shells

### Application shell (`devShells.application`)

Provides `purust`, `rustc`, `cargo`, `spago` `1.0.3`, `purs` `0.15.16` (for
`purs ide` editor support), `purs-tidy`, `purescript-language-server`, and
`git`:

```bash
nix develop github:0x000000000000000000001/purust#application
purust init hello && cd hello
purust --main Main -o hello && ./hello
```

### Contributor shell (`devShells.default`)

Opens immediately without rebuilding `packages.purust` on every source edit.
Provides `rustc`, `cargo`, `clippy`, `rustfmt`, `rust-analyzer`, `spago`
`1.0.3`, `purs` `0.15.16`, `purs-tidy`, `purescript-language-server`, Node.js
24, `esbuild`, `git`, and `nixpkgs-fmt`:

```bash
nix develop
npm ci
npm run build
npm run check && npm test
```

Non-flake users can enter the same locked default shell with `nix-shell` via
[`shell.nix`](../shell.nix).

## Checks

```bash
nix flake check -L
```

The flake runs three offline checks:

1. **`build`**: builds `packages.purust` purely from `spago.lock` and pinned
   store inputs.
2. **`smoke`**: verifies `purust --version`, `purust --help`, and clean error
   reporting outside a project.
3. **`application`**: runs `purust init` and compiles a custom PureScript +
   idiomatic Rust FFI module end-to-end via embedded `mu` and `cargo` with
   `CARGO_NET_OFFLINE=true` (using a local `--cargo-toml` system-allocator
   override for `mimalloc` inside the networkless sandbox), then executes both
   compiled native binaries and asserts their stdout.

A dedicated lightweight GitHub Actions workflow
([`.github/workflows/nix.yml`](../.github/workflows/nix.yml)) runs these checks
independently of the main release qualification pipeline in
[`.github/workflows/ci.yml`](../.github/workflows/ci.yml).

## Updating pins

Whenever you update `mu`, `purescript-backend-optimizer`, `purust-st`,
`purust-unsafe-coerce`, or `purust-assert` in
[`bootstrap-sources.json`](../bootstrap-sources.json):

1. Update the matching commit revision in [`flake.nix`](../flake.nix).
2. Refresh `flake.lock`:

   ```bash
   nix flake lock --update-input mu --update-input pbo
   ```

3. Re-verify with `nix flake check -L`.

`flake.nix` asserts exact revision equality against `bootstrap-sources.json` at
evaluation time so drift fails fast.
