#!/usr/bin/env node
// Run the TAST end-to-end test suite (`tests/tast/*.mjs`) using the local typed
// `purs` compiler fork discovered via PURS, PURUST_PURS, or sibling checkouts.
import { spawnSync } from "node:child_process";
import { existsSync, readdirSync } from "node:fs";
import { homedir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { findTypedCompiler } from "./native-workspace.mjs";

const root = fileURLToPath(new URL("../", import.meta.url));

function resolveTastPurs() {
  if (process.env.PURS) return resolve(process.env.PURS);
  try {
    return findTypedCompiler(root, process.env.PURUST_PURS);
  } catch {
    const localBin = join(homedir(), ".local/bin/purs");
    if (existsSync(localBin)) return localBin;
    throw new Error(
      "TAST tests require the typed PureScript compiler fork. Set PURS or PURUST_PURS, or build ../../purescript.",
    );
  }
}

const purs = resolveTastPurs();
const userArgs = process.argv.slice(2);
const targets =
  userArgs.length > 0
    ? userArgs
    : readdirSync(join(root, "tests/tast"))
        .filter((name) => name.endsWith(".mjs"))
        .sort()
        .map((name) => join("tests/tast", name));

const result = spawnSync(process.execPath, ["--test", ...targets], {
  cwd: root,
  stdio: "inherit",
  env: { ...process.env, PURS: purs, PURUST_PURS: purs },
});
if (result.error) throw result.error;
process.exit(result.status ?? 1);
