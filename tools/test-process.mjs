import { readFileSync } from "node:fs";
import { CommandRunner } from "./command-runner.mjs";

export { Interrupted } from "./command-runner.mjs";

export class TestProcesses extends CommandRunner {
  async run(label, command, args, { cwd, log, display = false } = {}) {
    this.checkInterrupted();
    console.log(`   [${label}] ${command} ${args.join(" ")}`);
    let status;
    try {
      status = await super.run(command, args, { cwd, log });
    } catch (error) {
      throw new Error(`${label}: ${error.message}`);
    }
    const output = log ? readFileSync(log, "utf8") : "";
    if ((display || status.code !== 0) && output) process.stdout.write(output.endsWith("\n") ? output : output + "\n");
    this.checkInterrupted();
    if (status.code !== 0) throw new Error(`${label} failed (${status.signal ?? "exit " + status.code})${log ? `; log: ${log}` : ""}`);
    return output;
  }
}
