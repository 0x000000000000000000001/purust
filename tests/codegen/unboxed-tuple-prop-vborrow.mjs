// Multi-type regression test (Rc + Arc/--threaded) for borrowing record fields
// (`GetProp`) and constructor fields (`GetCtorField`) projected from unboxed
// `Tuple`, `Maybe`, and `Either` bindings at `OpIsTag` / `Set.isEmpty`,
// `__vborrow`, and `__pborrow` call sites.
// Prevents E0382 use-after-move (from reboxing/moving an unboxed Tuple while
// still live) and E0505 borrow-across-move across Int, Number (NaN/-0.0/Inf),
// Boolean, String, Record, ADT, newtype, and Set/Map payloads.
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
    join(htdocsPurust, 'purust-arrays/src/**/*.purs'),
    join(htdocsPurust, 'purust-console/src/**/*.purs'),
    join(htdocsPurust, 'purust-effect/src/**/*.purs'),
    join(htdocsPurust, 'purust-enums/src/**/*.purs'),
    join(htdocsPurust, 'purust-foldable-traversable/src/**/*.purs'),
    join(htdocsPurust, 'purust-functions/src/**/*.purs'),
    join(htdocsPurust, 'purust-integers/src/**/*.purs'),
    join(htdocsPurust, 'purust-numbers/src/**/*.purs'),
    join(htdocsPurust, 'purust-ordered-collections/src/**/*.purs'),
    join(htdocsPurust, 'purust-partial/src/**/*.purs'),
    join(htdocsPurust, 'purust-prelude/src/**/*.purs'),
    join(htdocsPurust, 'purust-record/src/**/*.purs'),
    join(htdocsPurust, 'purust-refs/src/**/*.purs'),
    join(htdocsPurust, 'purust-st/src/**/*.purs'),
    join(htdocsPurust, 'purust-strings/src/**/*.purs'),
    join(htdocsPurust, 'purust-unfoldable/src/**/*.purs'),
    join(htdocsPurust, 'purust-unsafe-coerce/src/**/*.purs'),
    join(spagoP, 'bifunctors-6.1.0/src/**/*.purs'),
    join(spagoP, 'const-6.0.0/src/**/*.purs'),
    join(spagoP, 'contravariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'control-6.0.0/src/**/*.purs'),
    join(spagoP, 'distributive-6.0.0/src/**/*.purs'),
    join(spagoP, 'either-6.1.0/src/**/*.purs'),
    join(spagoP, 'exceptions-6.1.0/src/**/*.purs'),
    join(spagoP, 'exists-6.0.0/src/**/*.purs'),
    join(spagoP, 'functors-5.0.0/src/**/*.purs'),
    join(spagoP, 'gen-4.0.0/src/**/*.purs'),
    join(spagoP, 'identity-6.0.0/src/**/*.purs'),
    join(spagoP, 'invariant-6.0.0/src/**/*.purs'),
    join(spagoP, 'lazy-6.0.0/src/**/*.purs'),
    join(spagoP, 'lists-7.0.0/src/**/*.purs'),
    join(spagoP, 'maybe-6.0.0/src/**/*.purs'),
    join(spagoP, 'newtype-5.0.0/src/**/*.purs'),
    join(spagoP, 'nonempty-7.0.0/src/**/*.purs'),
    join(spagoP, 'orders-6.0.0/src/**/*.purs'),
    join(spagoP, 'profunctor-6.0.1/src/**/*.purs'),
    join(spagoP, 'safe-coerce-2.0.0/src/**/*.purs'),
    join(spagoP, 'tailrec-6.1.0/src/**/*.purs'),
    join(spagoP, 'transformers-6.1.0/src/**/*.purs'),
    join(spagoP, 'tuples-7.0.0/src/**/*.purs'),
    join(spagoP, 'type-equality-4.0.1/src/**/*.purs'),
  ];
}

test('GetProp over unboxed Tuple/Maybe/Either borrows cleanly at OpIsTag, __vborrow, and __pborrow', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-unboxed-tup-vborrow-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main, fuseModule, fuseWithVborrow, inspectMaybeRec, inspectEitherRec, partialMoveThenBorrow) where

import Prelude
import Control.Monad.State (State, get, modify_, runState)
import Data.Array as A
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Num
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Mode
  = ModeOff
  | ModeOn String

derive instance Eq Mode

newtype Label = Label String

type FusionState =
  { fuel :: Int
  , weight :: Number
  , active :: Boolean
  , mode :: Mode
  , label :: Label
  , workers :: Set String
  , guards :: Set String
  }

type ModInput =
  { name :: String
  , bindings :: Array (Array String)
  }

type FuseOut =
  { name :: String
  , bindings :: Array String
  , privateNames :: Set String
  }

-- Helper kept non-trivial so it stays outlined and gets __vborrow / __pborrow.
countWorkers :: Set String -> Int
countWorkers s =
  if Set.isEmpty s then 0
  else A.foldl (\\acc x -> acc + if x == "" then 0 else 1) 0 (A.fromFoldable s)

inspectState :: FusionState -> Boolean
inspectState st =
  st.active && st.fuel >= 0 && not (Set.isEmpty st.workers) && st.mode /= ModeOff

combineLastUse :: Set String -> Array (Array String) -> Int
combineLastUse ws chunks = countWorkers ws + A.length (A.concat chunks)

-- 1. Exact ThunkFusion pattern: read-only record/map params trigger __vborrow
--    companion on fuseModule itself while runState returns an unboxed Tuple
--    and Set.isEmpty selected.workers inspects GetProp (GetCtorField Tuple 1).
fuseModule :: ModInput -> Map String String -> FuseOut
fuseModule mod builders =
  let
    step xs = do
      st <- get
      if st.fuel <= 0 then pure xs
      else do
        let matched = A.filter (\\x -> Map.member x builders) xs
        if A.null matched then pure xs
        else do
          modify_ \\s -> s
            { fuel = s.fuel - 1
            , weight = s.weight + 0.5
            , workers = A.foldl (flip Set.insert) s.workers matched
            , guards = Set.insert mod.name s.guards
            }
          pure matched
    Tuple groupChunks selected = runState
      (traverse step mod.bindings)
      { fuel: 10
      , weight: -0.0
      , active: true
      , mode: ModeOn mod.name
      , label: Label mod.name
      , workers: Set.empty
      , guards: Set.empty
      }
  in
    if Set.isEmpty selected.workers then
      { name: mod.name, bindings: [], privateNames: Set.empty }
    else
      { name: mod.name
      , bindings: A.concat groupChunks
      , privateNames:
          Set.union
            (Set.map (\\x -> "w_" <> x) selected.workers)
            (Set.map (\\x -> "g_" <> x) selected.guards)
      }

-- 2. Calling non-inlined __vborrow / __pborrow helpers on GetProp (GetCtorField Tuple 1)
--    AND passing both tuple slots in a last-use multi-arg call (E0505 guard).
fuseWithVborrow :: ModInput -> Map String String -> Int
fuseWithVborrow mod builders =
  let
    Tuple groupChunks selected = runState
      (traverse (\\xs -> do
        let matched = A.filter (\\x -> Map.member x builders) xs
        modify_ \\s -> s { workers = A.foldl (flip Set.insert) s.workers matched }
        pure matched
      ) mod.bindings)
      { fuel: 5
      , weight: 1.5
      , active: true
      , mode: ModeOn "vb"
      , label: Label "vb"
      , workers: Set.empty
      , guards: Set.empty
      }
  in
    if not (inspectState selected) || countWorkers selected.workers == 0 then 0
    else combineLastUse selected.workers groupChunks + countWorkers selected.workers

-- 3. Unboxed Maybe returning a closed record with Set + Number (IEEE-754 edge cases)
mkMaybeState :: Boolean -> Number -> Maybe FusionState
mkMaybeState ok w =
  if not ok then Nothing
  else Just
    { fuel: 3
    , weight: w
    , active: true
    , mode: ModeOn "mb"
    , label: Label "mb"
    , workers: Set.singleton "k1"
    , guards: Set.empty
    }

inspectMaybeRec :: Boolean -> Number -> String
inspectMaybeRec ok w = case mkMaybeState ok w of
  Nothing -> "none"
  Just st ->
    if Set.isEmpty st.workers then "empty"
    else
      let
        tagOrStr = case st.label of Label s -> s
        wTag =
          if Num.isNaN st.weight then "nan"
          else if st.weight == (1.0 / 0.0) then "+inf"
          else if st.weight == (-1.0 / 0.0) then "-inf"
          else if st.weight == 0.0 && (1.0 / st.weight) < 0.0 then "-0.0"
          else show st.weight
      in tagOrStr <> ":" <> wTag <> ":" <> show (countWorkers st.workers)

-- 4. Unboxed Either returning a closed record with Set
mkEitherState :: Boolean -> Either FusionState FusionState
mkEitherState flag =
  let
    mk w ws =
      { fuel: 1
      , weight: w
      , active: flag
      , mode: if flag then ModeOn "r" else ModeOff
      , label: Label (if flag then "R" else "L")
      , workers: ws
      , guards: Set.singleton "g"
      }
  in if flag then Right (mk 2.5 (Set.fromFoldable [ "a", "b" ]))
     else Left (mk 0.5 (Set.singleton "l"))

inspectEitherRec :: Boolean -> String
inspectEitherRec flag = case mkEitherState flag of
  Left st ->
    if Set.isEmpty st.workers then "L0"
    else "L:" <> show (Set.size st.workers) <> ":" <> show (Set.size st.guards)
  Right st ->
    if Set.isEmpty st.workers then "R0"
    else "R:" <> show (countWorkers st.workers) <> ":" <> show (Set.size st.guards)

-- 5. Partial move of slot 0 followed by borrow of slot 1's record field
partialMoveThenBorrow :: ModInput -> Map String String -> Int
partialMoveThenBorrow mod builders =
  let
    Tuple groupChunks selected = runState
      (traverse (\\xs -> do
        let matched = A.filter (\\x -> Map.member x builders) xs
        modify_ \\s -> s { workers = A.foldl (flip Set.insert) s.workers matched }
        pure matched
      ) mod.bindings)
      { fuel: 2
      , weight: 0.0
      , active: true
      , mode: ModeOn "pm"
      , label: Label "pm"
      , workers: Set.empty
      , guards: Set.singleton "g0"
      }
    flat = A.concat groupChunks
  in
    if Set.isEmpty selected.workers then 0
    else A.length flat + Set.size selected.workers + Set.size selected.guards

main :: Effect Unit
main = do
  let
    builders = Map.fromFoldable [ Tuple "x" "1", Tuple "y" "2", Tuple "z" "3" ]
    mNonEmpty = { name: "M1", bindings: [ [ "x", "miss" ], [ "y", "z" ] ] }
    mEmpty = { name: "M0", bindings: [ [ "miss" ] ] }
    r1 = fuseModule mNonEmpty builders
    r2 = fuseModule mEmpty builders
    vb1 = fuseWithVborrow mNonEmpty builders
    vb0 = fuseWithVborrow mEmpty builders
    mb =
      [ inspectMaybeRec false 0.0
      , inspectMaybeRec true (-0.0)
      , inspectMaybeRec true (0.0 / 0.0)
      , inspectMaybeRec true (1.0 / 0.0)
      , inspectMaybeRec true (-1.0 / 0.0)
      ]
    ei = [ inspectEitherRec false, inspectEitherRec true ]
    pm = partialMoveThenBorrow mNonEmpty builders
  log ("r1=" <> r1.name <> ":" <> show r1.bindings <> ":" <> show (A.fromFoldable r1.privateNames))
  log ("r2=" <> r2.name <> ":" <> show r2.bindings <> ":" <> show (A.fromFoldable r2.privateNames))
  log ("vb=" <> show vb1 <> "," <> show vb0)
  log ("mb=" <> show mb)
  log ("ei=" <> show ei)
  log ("pm=" <> show pm)
`);

    const sources = collectSources();
    const expected = [
      'r1=M1:["x","y","z"]:["g_M1","w_x","w_y","w_z"]',
      'r2=M0:[]:[]',
      'vb=9,0',
      'mb=["none","mb:-0.0:1","mb:nan:1","mb:+inf:1","mb:-inf:1"]',
      'ei=["L:1:1","R:2:1"]',
      'pm=7',
    ].join('\n');

    for (const mode of ['rc', 'threaded']) {
      const outDir = join(dir, `out-${mode}`);
      const binPath = join(dir, `bin-${mode}`);
      const args = [
        '--release',
        '--no-gpu',
        '--no-auto-par',
        ...(mode === 'threaded' ? ['--threaded'] : []),
        '--main', 'Main',
        '--output', outDir,
        '-o', binPath,
        '--sources', join(dir, 'src/**/*.purs'),
        ...sources.flatMap((s) => ['--sources', s]),
      ];
      const build = spawnSync(launcher, args, {
        cwd: dir,
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: process.env.PURUST_JS ?? '1', CARGO_BUILD_JOBS: '2', GOMAXPROCS: '2', RAYON_NUM_THREADS: '2' },
      });
      assert.equal(build.status, 0, `${mode} build failed:\n${build.stdout}\n${build.stderr}`);

      const mainRs = readFileSync(join(outDir, 'purust_output/Purs_Main/src/lib.rs'), 'utf8');
      assert.ok(mainRs.includes('__vborrow('), `${mode}: expected __vborrow companion in Main`);
      // Verify fuseModule borrows (&purs_local_N.1) directly without reboxing Tuple::Tuple(__ub_0, __ub_1)
      const fuseIdx = mainRs.indexOf('fn Main_fuseModule__');
      assert.ok(fuseIdx >= 0, `${mode}: missing Main_fuseModule companion`);
      const fuseBody = mainRs.slice(fuseIdx, mainRs.indexOf('\n#[inline]\npub fn Main_fuseModule(', fuseIdx));
      assert.doesNotMatch(
        fuseBody,
        /match \(\{ let \(__ub_0, __ub_1\) = purs_local_/,
        `${mode}: fuseModule must borrow unboxed tuple field directly instead of move-reboxing`,
      );

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} execution failed:\n${run.stdout}\n${run.stderr}`);
      assert.equal(run.stdout.trim(), expected, `${mode} runtime mismatch:\n${run.stdout}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
