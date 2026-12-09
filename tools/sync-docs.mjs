#!/usr/bin/env node
// Keep version strings across README.md, install.sh, and docs/ synchronized with package.json.
// Usage:
//   node tools/sync-docs.mjs --check   (CI / check:docs — exits 1 on drift)
//   node tools/sync-docs.mjs --write   (updates managed version blocks in place)
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const pkg = JSON.parse(readFileSync(join(ROOT, "package.json"), "utf8"));
const VERSION = pkg.version;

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
