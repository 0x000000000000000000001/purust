// Like polypurs's Bench clock, use monotonic elapsed time, never Date.now().
import { performance } from "node:perf_hooks";

let quietFlag = process.env.PURUST_QUIET === "1";
let verboseFlag = process.env.PURUST_VERBOSE === "1";

export const now = () => performance.now();

export const setVerbosity = quiet => verbose => () => {
  quietFlag = Boolean(quiet);
  verboseFlag = Boolean(verbose);
  process.env.PURUST_QUIET = quietFlag ? "1" : "0";
  process.env.PURUST_VERBOSE = verboseFlag ? "1" : "0";
};

export const isQuiet = () => quietFlag;
export const isVerbose = () => verboseFlag;
