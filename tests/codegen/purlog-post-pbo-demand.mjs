// Multi-type regression test (Rc + Arc/--threaded) for Post-PBO `Purlog.Demand`
// and FFI-precise declaration pruning (`canSplit == true` with `__ffi_self__`
// callback preservation).
//
// Verifies:
//   1. Cross-module bindings referenced in CoreFn but fully inlined by PBO
//      (e.g. small generic/typeclass wrappers) are pruned from generated Rust
//      when Post-PBO demand is enabled, while preserved under
//      `PURUST_NO_POST_PBO_DEMAND=1`.
//   2. FFI-bearing modules with parseable `.rs` files (`canSplit == true`)
//      prune unused PureScript declarations while preserving PureScript helpers
//      invoked directly from the sibling `.rs` FFI file (`Mod_helper`).
//   3. Exact multi-type runtime semantics across Int, Number (NaN/-0.0/+Inf/-Inf),
//      Boolean, String, Record, ADT, and newtype in both Rc and Arc modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');
const htdocsPurust = join(root, '..');

function collectSources() {
  const spagoP = join(root, '.spago/p');
  return [
    join(htdocsPurust, 'purust-console/src/**/*.purs'),
    join(htdocsPurust, 'purust-effect/src/**/*.purs'),
    join(htdocsPurust, 'purust-enums/src/**/*.purs'),
    join(htdocsPurust, 'purust-functions/src/**/*.purs'),
    join(htdocsPurust, 'purust-integers/src/**/*.purs'),
    join(htdocsPurust, 'purust-numbers/src/**/*.purs'),
    join(htdocsPurust, 'purust-partial/src/**/*.purs'),
    join(htdocsPurust, 'purust-prelude/src/**/*.purs'),
    join(htdocsPurust, 'purust-strings/src/**/*.purs'),
    join(htdocsPurust, 'purust-unsafe-coerce/src/**/*.purs'),
    join(spagoP, 'bifunctors-6.1.0/src/**/*.purs'),
    join(spagoP, 'const-6.0.0/src/**/*.purs'),
    join(spagoP, 'contravariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'control-6.0.0/src/**/*.purs'),
    join(spagoP, 'distributive-6.0.0/src/**/*.purs'),
    join(spagoP, 'either-6.1.0/src/**/*.purs'),
    join(spagoP, 'functors-5.0.0/src/**/*.purs'),
    join(spagoP, 'gen-4.0.0/src/**/*.purs'),
    join(spagoP, 'identity-6.0.0/src/**/*.purs'),
    join(spagoP, 'invariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'maybe-6.0.0/src/**/*.purs'),
    join(spagoP, 'newtype-5.0.0/src/**/*.purs'),
    join(spagoP, 'orders-6.0.0/src/**/*.purs'),
    join(spagoP, 'profunctor-6.0.1/src/**/*.purs'),
    join(spagoP, 'safe-coerce-2.0.0/src/**/*.purs'),
    join(spagoP, 'tuples-7.0.0/src/**/*.purs'),
    join(spagoP, 'type-equality-4.0.1/src/**/*.purs'),
  ];
}

test('Post-PBO Purlog.Demand prunes PBO-inlined cross-module bindings and FFI-module dead decls while keeping FFI self-callbacks', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-post-pbo-demand-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });

    // 1. Pure helper module whose exported function is small enough to be fully
    //    inlined by PBO into Main, plus an internal dead chain only reachable via it.
    writeFileSync(join(dir, 'src/InlineLib.purs'), `module InlineLib
  ( Tag(..)
  , Score(..)
  , mkSummary
  ) where

import Prelude

data Tag = TagA String | TagB Int

newtype Score = Score Int

inlineStep :: Int -> Int
inlineStep x = x * 2 + 1

mkSummary :: { label :: String, n :: Int, flag :: Boolean, weight :: Number } -> { tag :: Tag, score :: Score, w :: Number, ok :: Boolean }
mkSummary r =
  { tag: if r.flag then TagA r.label else TagB (inlineStep r.n)
  , score: Score (inlineStep r.n)
  , w: r.weight
  , ok: r.flag
  }
`);

    // 2. FFI-bearing module (`canSplit == true`):
    //    - `ffiDoubleViaHelper` is a foreign fn calling PureScript `FfiLib_selfCallback`
    //    - `unusedDeadHelper` is NEVER called anywhere and MUST be pruned!
    writeFileSync(join(dir, 'src/FfiLib.purs'), `module FfiLib
  ( ffiDoubleViaHelper
  , selfCallback
  , unusedDeadHelper
  ) where

import Prelude

foreign import ffiDoubleViaHelper :: Int -> Int

selfCallback :: Int -> Int
selfCallback x = x * 3 + 7

unusedDeadHelper :: String -> String
unusedDeadHelper s = "DEAD_FFI_MOD_HELPER:" <> s <> s
`);

    writeFileSync(join(dir, 'src/FfiLib.rs'), `
pub fn FfiLib_ffiDoubleViaHelper(x: i64) -> i64 {
    let a = FfiLib_selfCallback(x);
    a.wrapping_mul(2)
}
`);

    // 3. Entry module testing multi-type payloads + IEEE-754 edge cases.
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Prelude
import Data.Number as Num
import Effect (Effect)
import Effect.Console (log)
import FfiLib (ffiDoubleViaHelper)
import InlineLib (Score(..), Tag(..), mkSummary)

showNumBits :: Number -> String
showNumBits x
  | Num.isNaN x = "NaN"
  | x == 0.0 && (1.0 / x) < 0.0 = "-0.0"
  | x == 0.0 = "+0.0"
  | x == Num.infinity = "+Inf"
  | x == negate Num.infinity = "-Inf"
  | otherwise = show x

showTag :: Tag -> String
showTag = case _ of
  TagA s -> "A:" <> s
  TagB i -> "B:" <> show i

main :: Effect Unit
main = do
  let s1 = mkSummary { label: "ok", n: 4, flag: true, weight: -0.0 }
  let s2 = mkSummary { label: "no", n: 5, flag: false, weight: Num.nan }
  let s3 = mkSummary { label: "inf", n: 1, flag: true, weight: Num.infinity }
  let s4 = mkSummary { label: "ninf", n: 2, flag: true, weight: negate Num.infinity }
  let Score sc1 = s1.score
  let Score sc2 = s2.score
  let ffiRes = ffiDoubleViaHelper 10
  log (showTag s1.tag <> "|" <> show sc1 <> "|" <> showNumBits s1.w <> "|" <> show s1.ok)
  log (showTag s2.tag <> "|" <> show sc2 <> "|" <> showNumBits s2.w <> "|" <> show s2.ok)
  log (showNumBits s3.w <> "|" <> showNumBits s4.w <> "|ffi=" <> show ffiRes)
`);

    const sources = [...collectSources(), join(dir, 'src/**/*.purs')];
    const expected = [
      'A:ok|9|-0.0|true',
      'B:11|11|NaN|false',
      '+Inf|-Inf|ffi=74',
    ].join('\n');

    for (const threaded of [false, true]) {
      const mode = threaded ? 'threaded' : 'rc';
      const outOn = join(dir, `out-on-${mode}`);
      const binOn = join(dir, `app-on-${mode}`);
      const resOn = spawnSync(launcher, [
        ...(threaded ? ['--threaded'] : []),
        ...sources.flatMap((s) => ['--sources', s]),
        '--output', join(dir, `cache-on-${mode}`),
        '--out', outOn,
        '--main', 'Main',
        '--bin', binOn,
      ], {
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: '1', CARGO_BUILD_JOBS: '2' },
      });
      assert.equal(resOn.status, 0, `${mode} ON build failed:\n${resOn.stdout}\n${resOn.stderr}`);

      const runOn = spawnSync(binOn, [], { encoding: 'utf8' });
      assert.equal(runOn.status, 0, `${mode} ON run failed:\n${runOn.stdout}\n${runOn.stderr}`);
      assert.equal(runOn.stdout.trim(), expected, `${mode} ON output mismatch`);

      // Verify FFI-bearing module pruned unusedDeadHelper while keeping selfCallback!
      const ffiRs = readFileSync(join(outOn, 'Purs_FfiLib/src/lib.rs'), 'utf8');
      assert.match(ffiRs, /fn FfiLib_selfCallback\b/, `${mode}: FFI self-callback must be preserved`);
      assert.doesNotMatch(ffiRs, /FfiLib_unusedDeadHelper/, `${mode}: unused PureScript fn in FFI module must be pruned`);

      // Verify Post-PBO pruned PBO-inlined cross-module bindings in InlineLib!
      const inlineRs = readFileSync(join(outOn, 'Purs_InlineLib/src/lib.rs'), 'utf8');
      assert.doesNotMatch(inlineRs, /fn InlineLib_mkSummary\b/, `${mode}: PBO-inlined mkSummary must be pruned post-PBO`);
      assert.doesNotMatch(inlineRs, /fn InlineLib_inlineStep\b/, `${mode}: PBO-inlined inlineStep must be pruned post-PBO`);
    }

    // Verify kill-switch PURUST_NO_POST_PBO_DEMAND=1 preserves pre-PBO behavior (emits InlineLib_mkSummary).
    const outOff = join(dir, 'out-off-rc');
    const resOff = spawnSync(launcher, [
      ...sources.flatMap((s) => ['--sources', s]),
      '--output', join(dir, 'cache-off-rc'),
      '--out', outOff,
      '--main', 'Main',
    ], {
      encoding: 'utf8',
      env: { ...process.env, PURUST_JS: '1', PURUST_NO_POST_PBO_DEMAND: '1' },
    });
    assert.equal(resOff.status, 0, `OFF emit failed:\n${resOff.stdout}\n${resOff.stderr}`);
    const inlineRsOff = readFileSync(join(outOff, 'Purs_InlineLib/src/lib.rs'), 'utf8');
    assert.match(inlineRsOff, /fn InlineLib_mkSummary\b/, 'PURUST_NO_POST_PBO_DEMAND=1 must keep pre-PBO mkSummary');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
