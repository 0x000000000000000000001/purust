import { readFileSync, statSync } from 'node:fs';
import { isAbsolute, join, relative, resolve } from 'node:path';

const setup = 'See tests/integration/README.md for the b8x integration setup.';

function requireDirectory(path) {
  if (!statSync(path, { throwIfNoEntry: false })?.isDirectory()) {
    throw new Error(`Missing integration directory: ${path}. ${setup}`);
  }
  return path;
}

export function requireB8x(root) {
  const b8x = resolve(root, '../../b8x');
  const mount = requireDirectory(join(b8x, 'run/bak'));
  return { b8x, mount, profile: join(mount, 'rust') };
}

export function requireOutput(path, mount) {
  const output = requireDirectory(resolve(path));
  if (mount) {
    const within = relative(mount, output);
    if (within === '..' || within.startsWith('../') || isAbsolute(within)) {
      throw new Error(`Integration output must be inside the Docker mount ${mount}: ${output}. ${setup}`);
    }
  }
  return output;
}

export function readB8xLock(profile) {
  const path = join(profile, 'spago.lock');
  if (!statSync(path, { throwIfNoEntry: false })?.isFile()) {
    throw new Error(`Missing b8x Rust profile lockfile: ${path}. ${setup}`);
  }
  return JSON.parse(readFileSync(path, 'utf8'));
}
