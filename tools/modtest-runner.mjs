import { existsSync, readdirSync, rmSync } from "node:fs";
import { basename, join } from "node:path";
import { fileURLToPath } from "node:url";
import { parseOptions, selectModules, UsageError } from "./test-selection.mjs";
import { Interrupted, TestProcesses } from "./test-process.mjs";

function pruneCargoTargets(directory) {
  const candidates = [
    join(directory, "output/purust_output/target"),
    join(directory, "tmp/integration-env/output/purust_output/target"),
  ];
  const fixturesDir = join(directory, "test-fixtures");
  if (existsSync(fixturesDir)) {
    for (const entry of readdirSync(fixturesDir, { withFileTypes: true })) {
      if (entry.isDirectory()) {
        candidates.push(join(fixturesDir, entry.name, "output/purust_output/target"));
      }
    }
  }
  for (const target of candidates) {
    rmSync(target, { recursive: true, force: true });
  }
}

const root = fileURLToPath(new URL("../", import.meta.url));
let processes;
try {
  const options = parseOptions(process.argv.slice(2));
  if (options.help) {
    console.log(`Usage: ./bin/modtest [modules...] [--all] [--skip-before NAME] [--keep-going] [--list] [-c]
With no module names, run all sibling purust-* repositories with an executable bin/test.
Resume is inclusive; names accept either prelude or purust-prelude.
--keep-going attempts all selected libraries after individual failures and prints a summary.
-c rebuilds the compiler once, before starting the selected module scripts.
Each sibling script still controls its own build, caches, and cleanup.`);
  } else {
    const modules = selectModules(root, options);
    for (const directory of modules) console.log(basename(directory));
    if (!options.list) {
      console.log(`Selected ${modules.length} modules (${options.resume ? "resume" : options.targets.length ? "explicit selection" : "all"}).`);
      processes = new TestProcesses();
      if (options.clean) await processes.run("build-purust", "npm", ["run", process.env.PURUST_JS === "1" ? "build" : "build:native", "--silent"], { cwd: root });
      const passed = [];
      const failed = [];
      for (const directory of modules) {
        const name = basename(directory);
        try {
          await processes.run(name, "./bin/test", [], { cwd: directory });
          passed.push(name);
        } catch (error) {
          if (error instanceof Interrupted || !options.keepGoing) throw error;
          failed.push({ name, message: error.message });
          console.error(`[FAILED] ${name}: ${error.message}`);
        } finally {
          // Each sibling Cargo target/ (and spec integration fixture target/) can
          // take 0.5-5 GB; prune after each library finishes to bound disk usage.
          pruneCargoTargets(directory);
        }
      }
      if (failed.length > 0) {
        console.log(`\nSummary: ${passed.length} passed, ${failed.length} failed (out of ${modules.length} modules).`);
        console.log("Failed modules:");
        for (const item of failed) console.log(`  - ${item.name}`);
        process.exitCode = 1;
      } else {
        console.log(`Summary: ${passed.length} modules passed.`);
      }
    }
  }
} catch (error) {
  console.error(`[FAILED] ${error.message}`);
  process.exitCode = error instanceof Interrupted ? error.exitCode : error instanceof UsageError ? 2 : 1;
} finally {
  processes?.dispose();
}
