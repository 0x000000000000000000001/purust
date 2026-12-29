#!/usr/bin/env node
// Package versioned purust release artifacts: deterministic npm tarball,
// verified native binary, lockfile inventory, CycloneDX 1.6 SBOM, release
// notes, unsigned build metadata, and SHA-256 checksums.
// Modeled directly on gopurs/tools/release/release-prepare.mjs.
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import {
  chmodSync,
  closeSync,
  copyFileSync,
  existsSync,
  mkdirSync,
  mkdtempSync,
  openSync,
  readFileSync,
  readSync,
  readdirSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { arch, platform, tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { withSbomSerialNumber } from "./release-sbom.mjs";

const REPO_URL = "https://github.com/0x000000000000000000001/purust";
const INSTALLER_URL = "https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh";

export function renderNpmReadme(version, { preview = false } = {}) {
  const ref = preview ? "main" : `v${version}`;
  return [
    "# purust",
    "",
    "Compile PureScript to **Rust** and standalone zero-GC **native executables**.",
    "",
    "> **Full documentation, benchmarks, and guides live on GitHub:**",
    `> ${REPO_URL}#readme`,
    "",
    "## Recommended install (standalone native binary, no Node.js required)",
    "",
    "```bash",
    `curl -fsSL ${INSTALLER_URL} | PURUST_VERSION=${version} sh`,
    "```",
    "",
    "Or install the latest release:",
    "",
    "```bash",
    `curl -fsSL ${INSTALLER_URL} | sh`,
    "```",
    "",
    "## Optional npm JS host",
    "",
    "This npm package distributes the Node.js host (`bin/purust` + `bin/purust.js`, Node.js 22+) for Spago/npm workspaces:",
    "",
    "```bash",
    `npm install --save-dev --ignore-scripts purust@${version}`,
    "```",
    "",
    "## Links",
    "",
    `- [README & Benchmarks](${REPO_URL}#readme)`,
    `- [Quickstart](${REPO_URL}/blob/${ref}/docs/quickstart.md)`,
    `- [Idiomatic Rust FFI](${REPO_URL}/blob/${ref}/docs/ffi-idiomatic.md)`,
    `- [Changelog](${REPO_URL}/blob/${ref}/CHANGELOG.md)`,
    `- [Releases](${REPO_URL}/releases/${preview ? "latest" : `tag/${ref}`})`,
    "",
  ].join("\n");
}

// Verify ELF or Mach-O binary header matches the declared release target
// without relying on external tools.
export function verifyNativeBinaryTarget(binaryPath, target) {
  const header = Buffer.alloc(24);
  const fd = openSync(binaryPath, "r");
  let bytesRead = 0;
  try {
    bytesRead = readSync(fd, header, 0, header.length, 0);
  } finally {
    closeSync(fd);
  }
  if (bytesRead < 20) {
    throw new Error(`Native binary is too small (${bytesRead} bytes): ${binaryPath}`);
  }
  const isElf = header[0] === 0x7f && header[1] === 0x45 && header[2] === 0x4c && header[3] === 0x46;
  const isMachO64LE = header.readUInt32LE(0) === 0xfeedfacf;
  const isMachO64BE = header.readUInt32BE(0) === 0xfeedfacf;

  if (target === "linux-amd64") {
    if (!isElf || header[4] !== 2) throw new Error(`Expected 64-bit ELF binary for linux-amd64: ${binaryPath}`);
    const machine = header[5] === 1 ? header.readUInt16LE(18) : header.readUInt16BE(18);
    if (machine !== 62) throw new Error(`Expected ELF x86_64 (62), got machine ${machine}: ${binaryPath}`);
    return "elf64-x86_64";
  }
  if (target === "linux-arm64") {
    if (!isElf || header[4] !== 2) throw new Error(`Expected 64-bit ELF binary for linux-arm64: ${binaryPath}`);
    const machine = header[5] === 1 ? header.readUInt16LE(18) : header.readUInt16BE(18);
    if (machine !== 183) throw new Error(`Expected ELF aarch64 (183), got machine ${machine}: ${binaryPath}`);
    return "elf64-aarch64";
  }
  if (target === "darwin-arm64") {
    if (!isMachO64LE && !isMachO64BE) {
      throw new Error(`Expected 64-bit Mach-O binary for darwin-arm64: ${binaryPath}`);
    }
    const cpuType = isMachO64LE ? header.readUInt32LE(4) : header.readUInt32BE(4);
    if (cpuType !== 0x0100000c) {
      throw new Error(`Expected Mach-O arm64 (0x0100000c), got 0x${cpuType.toString(16)}: ${binaryPath}`);
    }
    return "macho64-arm64";
  }
  throw new Error(`Unsupported release target: ${target}`);
}

export function packNpmArchive({ root, outDir, version, preview = false }) {
  const runNpm = (args, cwd) => execFileSync("npm", args, { cwd, encoding: "utf8", maxBuffer: 16 * 1024 * 1024 });
  const [dryRun] = JSON.parse(runNpm(["pack", "--dry-run", "--json", "--ignore-scripts"], root));
  const expectedPaths = dryRun.files.map((file) => file.path).sort();
  assert.ok(expectedPaths.includes("README.md"), "npm pack dry-run did not include README.md");

  const staging = mkdtempSync(join(tmpdir(), "purust-npm-pack-"));
  try {
    for (const relPath of expectedPaths) {
      const dest = join(staging, relPath);
      mkdirSync(dirname(dest), { recursive: true });
      if (relPath === "README.md") {
        writeFileSync(dest, renderNpmReadme(version, { preview }), "utf8");
        chmodSync(dest, 0o644);
      } else {
        const src = join(root, relPath);
        copyFileSync(src, dest);
        // Normalize permissions to Git's 0644/0755 set so tarballs are
        // byte-for-byte identical across Linux and macOS regardless of umask.
        chmodSync(dest, statSync(src).mode & 0o111 ? 0o755 : 0o644);
      }
    }
    const [archive] = JSON.parse(
      runNpm(["pack", "--ignore-scripts", "--json", "--pack-destination", outDir], staging),
    );
    const actualPaths = archive.files.map((file) => file.path).sort();
    assert.deepEqual(actualPaths, expectedPaths, "Staged npm archive inventory differs from root npm pack");
    return archive;
  } finally {
    rmSync(staging, { recursive: true, force: true });
  }
}

export function detectTarget() {
  return `${platform()}-${{ x64: "amd64", arm64: "arm64" }[arch()] ?? arch()}`;
}

function main() {
  const root = fileURLToPath(new URL("../../", import.meta.url));
  const options = {};
  for (let index = 2; index < process.argv.length; index += 1) {
    const arg = process.argv[index];
    if (arg === "--help" || arg === "-h") {
      console.log(
        "Usage: node tools/release/release-prepare.mjs --out DIRECTORY --native FILE [--target TARGET] [--preview]\nPackages the built compiler, npm tarball, CycloneDX SBOM, lockfile inventory, build metadata, release notes, and SHA-256 checksums. Final preparation requires a clean tree at the matching annotated version tag.",
      );
      process.exit(0);
    }
    if (arg === "--preview") options.preview = true;
    else if (["--out", "--native"].includes(arg) && process.argv[index + 1]) {
      options[arg.slice(2)] = resolve(process.argv[++index]);
    } else if (arg === "--target" && process.argv[index + 1]) {
      options.target = process.argv[++index];
    } else {
      throw new Error(`Unknown or incomplete option: ${arg}`);
    }
  }
  if (!options.out || !options.native) throw new Error("--out and --native are required");

  const command = (program, args, cwd = root) =>
    execFileSync(program, args, { cwd, encoding: "utf8", maxBuffer: 16 * 1024 * 1024 });
  const json = (file) => JSON.parse(readFileSync(join(root, file), "utf8"));
  const sha256 = (file) => createHash("sha256").update(readFileSync(file)).digest("hex");

  const metadata = json("package.json");
  const version = metadata.version;
  if (!/^\d+\.\d+\.\d+(?:-rc\.\d+)?$/.test(version)) {
    throw new Error(`Unsupported release version: ${version}`);
  }
  const lockfile = json("package-lock.json");
  if (lockfile.version !== version || lockfile.packages?.[""]?.version !== version) {
    throw new Error("package.json and package-lock.json release versions differ");
  }
  command(process.execPath, [join(root, "tools/sync-docs.mjs"), "--check"]);

  const target = options.target ?? detectTarget();
  if (!["linux-amd64", "linux-arm64", "darwin-arm64"].includes(target)) {
    throw new Error(`Unsupported release target: ${target}`);
  }

  const status = command("git", ["status", "--porcelain", "--untracked-files=all", "--", ":!bin/purust.js"]).trim();
  const commit = command("git", ["rev-parse", "HEAD"]).trim();
  const tag = `v${version}`;
  const changelog = readFileSync(join(root, "CHANGELOG.md"), "utf8");
  if (!options.preview) {
    if (status) {
      throw new Error("Release preparation requires a clean source tree; use --preview only for local review");
    }
    if (process.env.GITHUB_REF_TYPE === "tag" && process.env.GITHUB_REF_NAME !== tag) {
      throw new Error(`Workflow tag does not match ${tag}`);
    }
    if (
      command("git", ["cat-file", "-t", `refs/tags/${tag}`]).trim() !== "tag" ||
      command("git", ["rev-parse", `${tag}^{commit}`]).trim() !== commit
    ) {
      throw new Error(`HEAD must be the annotated tag ${tag}`);
    }
    if (!changelog.split(/\r?\n/).some((line) => line === `## [${version}]` || line.startsWith(`## [${version}] `))) {
      throw new Error(`Missing final changelog section for ${version}`);
    }
  }

  if (existsSync(options.out) && readdirSync(options.out).length) {
    throw new Error(`Output directory is not empty: ${options.out}`);
  }
  for (const file of ["bin/purust", "bin/purust.js", "bootstrap-sources.json", "package-lock.json", "spago.lock", "Cargo.toml"]) {
    if (!existsSync(join(root, file))) throw new Error(`Missing release input: ${file}`);
  }
  const nativeFormat = verifyNativeBinaryTarget(options.native, target);

  mkdirSync(options.out, { recursive: true });
  const prefix = `purust-${version}-${target}`;
  const writeJson = (name, value) => writeFileSync(join(options.out, name), JSON.stringify(value, null, 2) + "\n");

  const archive = packNpmArchive({ root, outDir: options.out, version, preview: Boolean(options.preview) });
  const nativeName = prefix;
  copyFileSync(options.native, join(options.out, nativeName));
  chmodSync(join(options.out, nativeName), 0o755);

  const inputFiles = ["package-lock.json", "spago.lock", "bootstrap-sources.json", "Cargo.toml"];
  for (const file of inputFiles) {
    copyFileSync(join(root, file), join(options.out, `${prefix}-${file}`));
  }
  const bootstrapName = `${prefix}-bootstrap-checksums.txt`;
  const bootstrapFiles = ["bin/purust", "bin/purust.js"];
  writeFileSync(
    join(options.out, bootstrapName),
    bootstrapFiles.map((file) => `${sha256(join(root, file))}  ${file}\n`).join(""),
  );

  // CycloneDX 1.6 build input inventory (npm, PureScript, Rust/Cargo, mu, PBO, purust-* ports).
  const sources = json("bootstrap-sources.json");
  const components = [];
  for (const [pkgPath, entry] of Object.entries(lockfile.packages ?? {})) {
    if (!pkgPath || !entry.version) continue;
    const name = pkgPath.split("node_modules/").at(-1);
    const component = {
      type: "library",
      "bom-ref": `npm:${pkgPath}`,
      name,
      version: entry.version,
      scope: entry.dev ? "optional" : "required",
      purl: `pkg:npm/${name.replace("@", "%40")}@${entry.version}`,
    };
    if (entry.license) component.licenses = [{ expression: entry.license }];
    if (entry.resolved?.startsWith("https://")) {
      component.externalReferences = [{ type: "distribution", url: entry.resolved }];
    }
    components.push(component);
  }
  const spago = json("spago.lock");
  for (const [name, entry] of Object.entries(spago.packages ?? {})) {
    const component = {
      type: "library",
      "bom-ref": `purescript:${name}`,
      name,
      version: entry.rev ?? entry.version ?? "local",
      scope: "required",
      properties: [{ name: "purust:ecosystem", value: "purescript" }],
    };
    if (entry.url) component.externalReferences = [{ type: "vcs", url: entry.url }];
    components.push(component);
  }
  const bootstrapEntries = [
    ["mu", sources.frontend, "library", "required"],
    ["purescript-backend-optimizer", sources.optimizer, "library", "required"],
    ["purwgsl", sources.kernel, "library", "required"],
    ["purlog", sources.purlog, "library", "required"],
    ["purescript-tast", sources.compiler, "application", "optional"],
    ...Object.entries(sources.libraries ?? {}).map(([name, src]) => [`purust-${name}`, src, "library", "optional"]),
  ];
  for (const [name, source, type, scope] of bootstrapEntries) {
    if (!source) continue;
    const component = {
      type,
      "bom-ref": `bootstrap:${name}`,
      name,
      version: source.rev ?? "vendored",
      scope,
    };
    if (source.url) component.externalReferences = [{ type: "vcs", url: source.url }];
    components.push(component);
  }
  const rustcVersion = command("rustc", ["--version"]).trim();
  const cargoVersion = command("cargo", ["--version"]).trim();
  const npmVersion = command("npm", ["--version"]).trim();
  components.push(
    {
      type: "application",
      "bom-ref": "toolchain:rustc",
      name: "rustc",
      version: rustcVersion.split(" ")[1] ?? rustcVersion,
      scope: "required",
    },
    {
      type: "application",
      "bom-ref": "toolchain:cargo",
      name: "cargo",
      version: cargoVersion.split(" ")[1] ?? cargoVersion,
      scope: "required",
    },
    {
      type: "application",
      "bom-ref": "toolchain:node",
      name: "node",
      version: process.version.slice(1),
      scope: "optional",
    },
  );

  const sbomName = `${prefix}-sbom.cdx.json`;
  writeJson(
    sbomName,
    withSbomSerialNumber({
      bomFormat: "CycloneDX",
      specVersion: "1.6",
      version: 1,
      metadata: {
        component: {
          type: "application",
          "bom-ref": "purust",
          name: "purust",
          version,
          licenses: [{ expression: metadata.license }],
        },
        properties: [
          {
            name: "purust:inventory-scope",
            value:
              "Compiler source and build dependencies, including npm development tools, embedded mu/PBO, and purust-* library pins",
          },
          { name: "purust:source-commit", value: commit },
          { name: "purust:target", value: target },
        ],
      },
      components,
      dependencies: [{ ref: "purust", dependsOn: components.map((c) => c["bom-ref"]) }],
    }),
  );

  const notesName = `${prefix}-release-notes.md`;
  const section =
    changelog.split(/^## /m).find((s) => s.startsWith(`[${version}]`)) ??
    (options.preview ? changelog.split(/^## /m).find((s) => s.startsWith("[Unreleased]")) : null);
  const docsUrl = `${REPO_URL}/blob/${options.preview ? "main" : tag}/docs`;
  const guides = options.preview
    ? ""
    : `\n## Getting started\n\n[Quickstart](${docsUrl}/quickstart.md) · [Idiomatic Rust FFI](${docsUrl}/ffi-idiomatic.md) · [Libraries](${docsUrl}/libraries.md)\n\nThese guides use this release's compiler and library revisions.\n`;
  writeFileSync(
    join(options.out, notesName),
    `# purust ${version}${options.preview ? " - local preview" : ""}\n\n${section ? `## ${section.trimEnd()}` : "No release notes prepared."}\n${guides}`,
  );

  const artifacts = [
    archive.filename,
    nativeName,
    sbomName,
    notesName,
    bootstrapName,
    ...inputFiles.map((file) => `${prefix}-${file}`),
  ]
    .sort()
    .map((name) => ({ name, sha256: sha256(join(options.out, name)) }));

  writeJson(`${prefix}-build.json`, {
    schema: 1,
    version,
    target,
    source: { commit, tag: options.preview ? null : tag, dirty: Boolean(status) },
    preview: Boolean(options.preview),
    tools: { node: process.version, npm: npmVersion, rustc: rustcVersion, cargo: cargoVersion },
    nativeBinaryFormat: nativeFormat,
    inputs: Object.fromEntries(inputFiles.map((file) => [file, sha256(join(root, file))])),
    artifacts,
    attestation:
      "This file is unsigned build metadata. The tagged CI workflow signs build provenance and SBOM attestations with GitHub OIDC/Sigstore.",
  });

  const files = readdirSync(options.out).sort();
  writeFileSync(
    join(options.out, `${prefix}-SHA256SUMS`),
    files.map((file) => `${sha256(join(options.out, file))}  ${file}\n`).join(""),
  );

  console.log(
    JSON.stringify(
      {
        version,
        target,
        preview: Boolean(options.preview),
        directory: options.out,
        tarball: archive.filename,
        native: nativeName,
        sbom: sbomName,
      },
      null,
      2,
    ),
  );
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main();
}
