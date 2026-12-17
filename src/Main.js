export const cliArgs = () => process.argv.slice(2);

export const startCpuProfile = () => {};

export const stopCpuProfile = () => {};

export const exitFailure = () => {
  process.exit(1);
};

export const exitSuccess = () => {};
