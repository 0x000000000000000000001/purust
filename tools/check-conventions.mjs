#!/usr/bin/env node
// Repository maintainability and structural convention guardrails for purust.
//
// Enforces:
//   1. No symlinks cluttering tools/
//   2. No ephemeral wave-numbered test filenames (*wave*.mjs) under tests/
//   3. Module doc-headers (-- |) on structured subsystem modules
//   4. Module size ceilings (default <= 800 lines; reviewed exceptions pinned in
//      tools/conventions-baseline.json (growing past a baseline fails CI, and
//      shrinking below the default limit prompts removing the exception)
//   5. Purust.CodeGen remains a compact orchestration hub (<= 750 lines, 0 foreign imports)
//   6. No em-dashes in source code, tools, or active documentation
import { existsSync, lstatSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { join, relative, sep } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const BASELINE_PATH = join(ROOT, "tools/conventions-baseline.json");
const DEFAULT_MAX_LINES = 800;
const CODEGEN_HUB_MAX_LINES = 750;

const toPosix = (p) => p.split(sep).join("/");

const walk = (dir, out = []) => {
  for (const entry of readdirSync(dir, { withFileTypes: true }).sort((a, b) => a.name.localeCompare(b.name))) {
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      if (["node_modules", "output", "target", ".spago", ".git", "fixtures", "artifacts"].includes(entry.name)) {
        continue;
      }
      walk(full, out);
    } else {
      out.push(full);
    }
  }
  return out;
};

const countLines = (file) => readFileSync(file, "utf8").split("\n").length;

// Every PureScript module under src/ must start with a leading `-- | ` responsibility header.

function main() {
  const updateBaseline = process.argv.includes("--update-baseline");
  const errors = [];
  const notices = [];

  // 1. Zero symlinks under tools/
  for (const entry of readdirSync(join(ROOT, "tools"))) {
    const full = join(ROOT, "tools", entry);
    if (lstatSync(full).isSymbolicLink()) {
      errors.push(`tools/${entry}: symlinks are not allowed in tools/`);
    }
  }

  // 2. Zero ephemeral wave-numbered filenames under tests/
  for (const file of walk(join(ROOT, "tests"))) {
    const rel = toPosix(relative(ROOT, file));
    if (/(?:^|[/-])wave\d*[^/]*\.mjs$/i.test(rel)) {
      errors.push(`${rel}: rename ephemeral wave* test file to a descriptive feature name`);
    }
  }

  // 3. Scan src/**/*.purs line counts & headers
  const pursFiles = walk(join(ROOT, "src")).filter((f) => f.endsWith(".purs"));
  const actualOversized = {};

  for (const file of pursFiles) {
    const rel = toPosix(relative(ROOT, file));
    const text = readFileSync(file, "utf8");
    const lines = text.split("\n").length;

    if (lines > DEFAULT_MAX_LINES) {
      actualOversized[rel] = lines;
    }

    if (!text.startsWith("-- | ")) {
      errors.push(`${rel}: missing leading '-- | ' module responsibility docstring`);
    }
  }

  // 4. Purust.CodeGen hub invariants
  const codegenHub = join(ROOT, "src/Purust/CodeGen.purs");
  const hubText = readFileSync(codegenHub, "utf8");
  const hubLines = hubText.split("\n").length;
  if (hubLines > CODEGEN_HUB_MAX_LINES) {
    errors.push(`src/Purust/CodeGen.purs: hub grew to ${hubLines} lines (max ${CODEGEN_HUB_MAX_LINES})`);
  }
  if (/^foreign\s+import\b/m.test(hubText)) {
    errors.push("src/Purust/CodeGen.purs: foreign imports belong in Purust.CodeGen.TypeRepr, not the CodeGen hub");
  }

  // 5. Compare oversized modules against conventions-baseline.json
  if (updateBaseline) {
    const payload = {
      schema: 1,
      default_max_lines: DEFAULT_MAX_LINES,
      codegen_hub_max_lines: CODEGEN_HUB_MAX_LINES,
      module_line_limits: Object.fromEntries(
        Object.entries(actualOversized).sort(([a], [b]) => a.localeCompare(b)),
      ),
    };
    writeFileSync(BASELINE_PATH, JSON.stringify(payload, null, 2) + "\n");
    console.log(
      `Updated ${toPosix(relative(ROOT, BASELINE_PATH))} (${Object.keys(actualOversized).length} reviewed exceptions over ${DEFAULT_MAX_LINES} lines).`,
    );
    return;
  }

  if (!existsSync(BASELINE_PATH)) {
    errors.push("Missing tools/conventions-baseline.json (run with --update-baseline to initialize)");
  } else {
    const baseline = JSON.parse(readFileSync(BASELINE_PATH, "utf8"));
    const limits = baseline.module_line_limits || {};

    for (const [rel, lines] of Object.entries(actualOversized)) {
      const cap = limits[rel];
      if (cap == null) {
        errors.push(`${rel}: ${lines} lines exceeds default limit (${DEFAULT_MAX_LINES}); split the module`);
      } else if (lines > cap) {
        errors.push(`${rel}: grew from ${cap} to ${lines} lines (baseline ceiling exceeded)`);
      }
    }

    for (const [rel, cap] of Object.entries(limits)) {
      const full = join(ROOT, rel);
      if (!existsSync(full)) {
        errors.push(`tools/conventions-baseline.json: stale entry for deleted module ${rel}`);
      } else {
        const lines = countLines(full);
        if (lines <= DEFAULT_MAX_LINES) {
          errors.push(`tools/conventions-baseline.json: ${rel} shrank to ${lines} lines (<= ${DEFAULT_MAX_LINES}); remove obsolete exception`);
        } else if (lines < cap - 50) {
          notices.push(`${rel}: shrank from ${cap} to ${lines} lines (consider tightening conventions-baseline.json)`);
        }
      }
    }
  }

  // 6. Zero em-dashes in source code, tools, bench, examples, and active documentation
  const emDashRoots = [
    ...walk(join(ROOT, "src")),
    ...walk(join(ROOT, "tools")),
    ...walk(join(ROOT, "bench")),
    ...walk(join(ROOT, "examples")),
    ...walk(join(ROOT, "docs")).filter((f) => !toPosix(relative(ROOT, f)).startsWith("docs/archive/") && !/\.(?:svg|png|jpe?g|webp|gif|ico)$/i.test(f)),
    ...["README.md", "CHANGELOG.md", "CONTRIBUTING.md", "CODE_OF_CONDUCT.md", "SECURITY.md"]
      .map((name) => join(ROOT, name))
      .filter(existsSync),
  ];
  for (const file of emDashRoots) {
    if (file.endsWith(".json")) continue;
    const text = readFileSync(file, "utf8");
    if (text.includes("\u2014")) {
      errors.push(`${toPosix(relative(ROOT, file))}: contains an em-dash (U+2014); use standard punctuation`);
    }
  }

  for (const n of notices) console.log(`NOTE: ${n}`);
  if (errors.length > 0) {
    console.error("Convention check failed:");
    for (const err of errors) console.error(`  - ${err}`);
    process.exit(1);
  }
  console.log(
    `Convention check passed: ${pursFiles.length} PureScript modules checked, CodeGen hub=${hubLines} lines, 0 tools symlinks, 0 wave* test names.`,
  );
}

main();
