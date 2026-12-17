#!/usr/bin/env node
// Keep version strings across README.md, install.sh, and docs/ synchronized with package.json.
// Usage:
//   node tools/sync-docs.mjs --check   (CI / check:docs: exits 1 on drift)
//   node tools/sync-docs.mjs --write   (updates managed version blocks in place)
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const pkg = JSON.parse(readFileSync(join(ROOT, "package.json"), "utf8"));
const sources = JSON.parse(readFileSync(join(ROOT, "bootstrap-sources.json"), "utf8"));
const VERSION = pkg.version;
const TAG = `v${VERSION}`;
const REPO = "https://github.com/0x000000000000000000001/purust";

const fence = (lang, lines) => "```" + lang + "\n" + lines.join("\n") + "\n```";
const libraryEntries = Object.entries(sources.libraries ?? {}).sort(([a], [b]) => a.localeCompare(b));
const libPin = (name) => {
  const pin = sources.libraries?.[name];
  if (!pin || !/^[a-f0-9]{40}$/.test(pin.rev) || !pin.url) {
    throw new Error(`bootstrap-sources.json: invalid library pin for ${name}`);
  }
  return pin;
};
const extraPackagesLines = (entries) => [
  "  extraPackages:",
  ...entries.flatMap(([name, pin]) => [`    ${name}:`, `      git: ${pin.url}`, `      ref: ${pin.rev}`]),
];
const catalogTable = [
  "| Package | Repository | Pinned commit |",
  "| --- | --- | --- |",
  ...libraryEntries.map(([name, pin]) => {
    const repoUrl = pin.url.replace(/\.git$/, "");
    const repoName = repoUrl.split("/").pop();
    return `| \`${name}\` | [${repoName}](${repoUrl}) | \`${pin.rev.slice(0, 12)}\` |`;
  }),
].join("\n");
const catalogBlock = [
  `Pinned revisions for \`${TAG}\` from [\`bootstrap-sources.json\`](${REPO}/blob/${TAG}/bootstrap-sources.json) (${libraryEntries.length} ports):`,
  "",
  "<details>",
  `<summary>Copy-pasteable <code>workspace.extraPackages</code> snippet (all ${libraryEntries.length} ports)</summary>`,
  "",
  fence("yaml", ["workspace:", "  packageSet:", "    registry: 77.10.1", ...extraPackagesLines(libraryEntries)]),
  "",
  "</details>",
  "",
  catalogTable,
].join("\n");
const quickstartCloneBlock = fence("bash", [
  "cd ..",
  ...["prelude", "effect", "console"].flatMap((name) => {
    const pin = libPin(name);
    return [`git clone ${pin.url}`, `git -C purust-${name} checkout --detach ${pin.rev}`];
  }),
  "cd hello",
]);
const quickstartSpagoBlock = fence("yaml", [
  "package:",
  "  name: hello",
  "  dependencies:",
  "    - prelude",
  "    - effect",
  "    - console",
  "",
  "workspace:",
  "  packageSet:",
  "    registry: 77.10.1",
  ...extraPackagesLines(["prelude", "effect", "console"].map((name) => [name, libPin(name)])),
]);
const migrationLibrariesBlock = [
  `Pinned revisions for \`${TAG}\` from [\`bootstrap-sources.json\`](${REPO}/blob/${TAG}/bootstrap-sources.json) (see the [Libraries guide](libraries.md) for all ${libraryEntries.length} ports):`,
  "",
  fence("yaml", [
    "workspace:",
    "  packageSet:",
    "    registry: 77.10.1",
    ...extraPackagesLines(["prelude", "effect", "console", "arrays", "strings"].map((name) => [name, libPin(name)])),
  ]),
].join("\n");

const replaceBlock = (text, name, content) => {
  const start = `<!-- purust:${name}:start -->`;
  const end = `<!-- purust:${name}:end -->`;
  const startIdx = text.indexOf(start);
  const endIdx = text.indexOf(end);
  if (startIdx === -1 || endIdx === -1 || endIdx < startIdx) {
    throw new Error(`Missing sync markers ${start} .. ${end}`);
  }
  return text.slice(0, startIdx + start.length) + "\n" + content.trimEnd() + "\n" + text.slice(endIdx);
};

const TARGETS = [
  {
    path: "README.md",
    update: (text) =>
      replaceBlock(
        replaceBlock(
          text,
          "install",
          `Pin a specific version (\`${VERSION}\`; \`install.sh\` verifies SHA-256 automatically):

\`\`\`bash
# Installer script
curl -fsSL https://raw.githubusercontent.com/0x000000000000000000001/purust/main/install.sh | PURUST_VERSION=${VERSION} sh

# Optional npm package (JS host on Node.js 22+, for Spago/npm workspaces)
npm install --save-dev --save-exact --ignore-scripts purust@${VERSION}

# Source checkout
git clone https://github.com/0x000000000000000000001/purust.git && cd purust && git checkout v${VERSION}
\`\`\`

- **Manual binary:** download \`purust-${VERSION}-<target>\` and \`purust-${VERSION}-<target>-SHA256SUMS\` from [release \`v${VERSION}\`](https://github.com/0x000000000000000000001/purust/releases/tag/v${VERSION}) (or [all releases](https://github.com/0x000000000000000000001/purust/releases)), verify, \`chmod +x\`, and place on \`PATH\` as \`purust\`.`,
        ),
        "source-version",
        `For installation, start with the [latest published release](${REPO}/releases/latest)
and the guides at its tag. This guide targets the version in this checkout:
\`purust@${VERSION}\`.`,
      ),
  },
  {
    path: "docs/quickstart.md",
    update: (text) =>
      replaceBlock(
        replaceBlock(text, "libraries-clone", quickstartCloneBlock),
        "libraries-spago",
        quickstartSpagoBlock,
      ),
  },
  {
    path: "docs/migration.md",
    update: (text) => replaceBlock(text, "libraries-migration", migrationLibrariesBlock),
  },
  {
    path: "docs/libraries.md",
    update: (text) => replaceBlock(text, "libraries-catalog", catalogBlock),
  },
  {
    path: "docs/publication-scope.md",
    update: (text) =>
      text.replace(
        /(\|\s*Source version\s*\|\s*\[`package\.json`\]\(\.\.\/package\.json\)\s*\(`)([^`]+)(`\)\s*\|)/,
        `$1${VERSION}$3`,
      ),
  },
  {
    path: "install.sh",
    update: (text) =>
      text
        .replace(/(PURUST_VERSION=)[0-9]+\.[0-9]+\.[0-9]+(-[A-Za-z0-9.]+)?/g, `$1${VERSION}`)
        .replace(/(\(e\.g\. )[0-9]+\.[0-9]+\.[0-9]+( or v)[0-9]+\.[0-9]+\.[0-9]+(\))/g, `$1${VERSION}$2${VERSION}$3`),
  },
];

function main() {
  const mode = process.argv.includes("--write") ? "write" : "check";
  const drifted = [];
  for (const target of TARGETS) {
    const full = join(ROOT, target.path);
    const before = readFileSync(full, "utf8");
    const after = target.update(before);
    if (after !== before) {
      if (mode === "write") {
        writeFileSync(full, after);
        console.log(`Synced ${target.path} -> ${VERSION}`);
      } else {
        drifted.push(target.path);
      }
    }
  }
  if (mode === "check") {
    if (drifted.length > 0) {
      console.error(`Version sync drift detected for purust@${VERSION} in: ${drifted.join(", ")}`);
      console.error("Run `node tools/sync-docs.mjs --write` to synchronize.");
      process.exit(1);
    }
    console.log(`Docs version sync OK (${VERSION}): ${TARGETS.map((t) => t.path).join(", ")}`);
  }
}

main();
