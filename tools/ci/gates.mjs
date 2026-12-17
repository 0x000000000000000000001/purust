// Declared CI test inventories for quick Linux, ARM64 arch checks, and full
// 3-platform release qualification.
import { existsSync, readdirSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../../", import.meta.url));
const codegenDir = join(root, "tests/codegen");

export function listCodegenTests() {
  return readdirSync(codegenDir)
    .filter((name) => name.endsWith(".mjs"))
    .sort();
}

export const ALL_CODEGEN_TESTS = Object.freeze(listCodegenTests());

// Architecture-sensitive codegen and runtime contracts exercised natively on
// linux-arm64 during quick PR/branch CI (full/tag runs execute everything on
// linux-amd64, linux-arm64, and darwin-arm64).
export const ARCH_SENSITIVE_CODEGEN_TESTS = Object.freeze([
  "int32-semantics.mjs",
  "primitive-modulo.mjs",
  "utf16-values.mjs",
  "perceus-threaded-adts.mjs",
  "threaded-runtime.mjs",
  "threading-autodetect.mjs",
  "idiomatic-ffi-ergonomics.mjs",
  "optimizer-passes-rc-arc.mjs",
  "unboxed-collections-and-monomorph.mjs",
  "inline-records-and-runtime-passes.mjs",
  "compiler-runtime-guardrails.mjs",
  "workspace-grouping.mjs",
]);

for (const name of ARCH_SENSITIVE_CODEGEN_TESTS) {
  if (!existsSync(join(codegenDir, name))) {
    throw new Error(`Declared arch-sensitive CI test is missing: tests/codegen/${name}`);
  }
}

// Representative upstream PureScript passing fixtures run on every quick CI
// check (full/tag runs execute all ~300+ active upstream passing fixtures
// across 4 shards in both Release and --dev profiles).
export const QUICK_PASSING_FIXTURES = Object.freeze([
  "Fib.purs",
  "TCO.purs",
  "Records.purs",
  "Newtype.purs",
  "CaseInDo.purs",
  "Guards.purs",
  "MutRec.purs",
  "NumberLiterals.purs",
  "Operators.purs",
  "PatternMatching.purs",
  "PolyLabels.purs",
  "Rank2Types.purs",
  "Recursion.purs",
  "StringEscapes.purs",
  "ZeroFillShiftRight.purs",
].filter((name) => name !== "PolyLabels.purs" && name !== "NumberLiterals.purs"));

// Representative sibling purust-* libraries run on quick CI (full/tag runs
// execute all 57 pinned purust-* libraries across 4 shards).
export const QUICK_LIBRARIES = Object.freeze([
  "prelude",
  "effect",
  "console",
  "arrays",
  "strings",
  "exceptions",
  "refs",
  "st",
  "record",
  "foreign-object",
  "ordered-collections",
  "aff",
  "avar",
]);
