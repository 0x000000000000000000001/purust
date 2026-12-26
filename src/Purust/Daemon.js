// JS host fallback stubs for Purust.Daemon (daemon mode requires native Unix binary).

export const isDaemonSupported = false;

export const daemonEnvEnabled = () => false;

export const isInteractiveStderr = () => {
  const ci = (process.env.CI || "").trim();
  if (ci && ci !== "0" && ci.toLowerCase() !== "false") return false;
  return Boolean(process.stderr && process.stderr.isTTY);
};

export const exitProcessArena = () => {};

export const currentWorkingDir = () => process.cwd();

export const defaultSocketPath = () => "";

export const daemonStart = () => () => ({
  ok: false,
  alreadyRunning: false,
  message: "purust daemon requires the native Unix binary",
});

export const daemonStop = () => () => ({
  ok: true,
  wasRunning: false,
  message: "purust daemon not running (JS host)",
});

export const daemonStatus = () => () => ({
  running: false,
  message: "purust daemon not running (JS host)",
});

export const daemonClientBuild = () => () => () => ({
  fallback: true,
  exitCode: 0,
});

export const daemonBind = () => () => ({
  ok: false,
  error: "purust daemon requires the native Unix binary",
  server: null,
});

export const daemonAccept = () => () => ({
  kind: "eof",
  cwd: "",
  args: [],
  envPairs: [],
  conn: null,
});

export const daemonReplyStatus = () => () => () => () => {};
export const daemonReplyStop = () => () => {};
export const daemonReplyBuild = () => () => () => () => () => {};
export const daemonCloseServer = () => () => {};

export const runCapturedInDirImpl = () => () => () => () => ({
  exitCode: 1,
  stdout: "",
  stderr: "[purust] error: daemon requires the native Unix binary\n",
});

export const newLatch = () => ({ ok: true, error: "" });

export const signalLatch = (latch) => (isErr) => (errMsg) => () => {
  latch.ok = !isErr;
  latch.error = errMsg;
};

export const waitLatch = (latch) => () => ({ ok: latch.ok, error: latch.error });

export const exitWithCode = (code) => () => {
  process.exit(code);
};
