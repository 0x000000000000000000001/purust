export const cliArgs = () => process.argv.slice(2);

export const exitFailure = () => {
  process.exit(1);
};
