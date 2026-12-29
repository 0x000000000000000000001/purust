// Multi-type regression test (Rc + Arc/--threaded) for scalarized record
// accumulator folds (`EmitFoldRecAcc` and `EmitFoldRec`) with batch string
// set/map inserts (`__fl_bsi_`) and linear string maps (`__fl_sm_`).
// Ensures every `__fl_bsi_` and `__fl_sm_` update evaluates conditions, keys,
// and values against the OLD values of all scalar/record/ADT/String accumulator
// fields BEFORE mutating those fields (`__fl_acc_x = __fl_nx_i`).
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
    join(spagoP, 'tuples-7.0.0/src/**/*.purs'),
    join(spagoP, 'type-equality-4.0.1/src/**/*.purs'),
  ];
}

test('batch-set-insert and linear-str-map record accumulators read old fields before scalar updates', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-fold-bsi-order-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Set (Set)
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

data Kind
  = KKeep
  | KSkip

derive instance Eq Kind

newtype Tag = Tag String

type Stmt =
  { name :: String
  , runtimeHelpers :: Array String
  , weight :: Number
  }

-- 1. EmitFoldRecAcc: direct conditional Set.insert reading old Int field \`ix\`
collectDirect :: Set Int -> Set String -> Array Stmt -> Set String
collectDirect kept acc stmts =
  ( foldl
      ( \\s st ->
          { ix: s.ix + 1
          , h:
              if Set.member s.ix kept then Set.insert st.name s.h
              else s.h
          }
      )
      { ix: 0, h: acc }
      stmts
  ).h

-- 2. EmitFoldRecAcc: nested Array.foldl Set.insert (BundleShake.collectLiveHelpers pattern)
collectNestedExpr :: Set Int -> Set String -> Array Stmt -> Set String
collectNestedExpr kept acc stmts =
  ( A.foldl
      ( \\s st ->
          { ix: s.ix + 1
          , h:
              if Set.member s.ix kept then A.foldl (\\h x -> Set.insert x h) s.h st.runtimeHelpers
              else s.h
          }
      )
      { ix: 0, h: acc }
      stmts
  ).h

-- 3. EmitFoldRec: let-bound scalarized fold returning both scalar and batch-set fields
collectNestedLet :: Set Int -> Set String -> Array Stmt -> { count :: Int, items :: Set String }
collectNestedLet kept acc stmts =
  let
    r = A.foldl
      ( \\s st ->
          { ix: s.ix + 1
          , h:
              if Set.member s.ix kept then A.foldl (\\h x -> Set.insert x h) s.h st.runtimeHelpers
              else s.h
          }
      )
      { ix: 0, h: acc }
      stmts
  in { count: r.ix, items: r.h }

-- 4. Multi-type unconditional + conditional batch-set-insert reading old Int, Number,
--    Boolean, String (non-Copy), Record, ADT, and newtype accumulator fields.
collectMultiType :: Set String -> Array Stmt -> { ix :: Int, score :: Number, items :: Set String }
collectMultiType initSet stmts =
  let
    r = A.foldl
      ( \\s st ->
          let
            Tag curTag = s.tag
            label = curTag <> ":" <> show s.ix <> ":" <> show s.score <> ":" <> show s.meta.rev <> ":" <> st.name
          in
            { ix: s.ix + 1
            , score: s.score + st.weight
            , flip: not s.flip
            , tag: Tag (curTag <> "!")
            , meta: { rev: s.meta.rev + 10 }
            , kind: if s.kind == KKeep then KSkip else KKeep
            , h:
                if s.flip && s.kind == KKeep then Set.insert label s.h
                else Set.insert ("uncond:" <> curTag <> ":" <> show s.ix) s.h
            }
      )
      { ix: 0
      , score: 0.25
      , flip: true
      , tag: Tag "p"
      , meta: { rev: 1 }
      , kind: KKeep
      , h: initSet
      }
      stmts
  in { ix: r.ix, score: r.score, items: r.h }

-- 5. Dual batch-set fields + interleaved scalar fields (testing both field orders)
collectDualSets :: Set Int -> Set String -> Set String -> Array Stmt -> { a :: Set String, b :: Set String, ix :: Int }
collectDualSets kept s0 s1 stmts =
  let
    r = A.foldl
      ( \\s st ->
          { aIx: s.aIx + 1
          , bSet: if Set.member s.aIx kept then Set.insert (s.cPrefix <> ":" <> st.name) s.bSet else s.bSet
          , cPrefix: s.cPrefix <> "_" <> st.name
          , dSet: Set.insert (show s.aIx <> ":" <> s.cPrefix) s.dSet
          }
      )
      { aIx: 0, bSet: s0, cPrefix: "init", dSet: s1 }
      stmts
  in { a: r.bSet, b: r.dSet, ix: r.aIx }

-- 6. Linear string map (__fl_sm_) initialized with Map.empty whose key reads a mutated String field
collectLinearStrMapKey :: Array Stmt -> Map String Int
collectLinearStrMapKey stmts =
  ( A.foldl
      ( \\s st ->
          { curKey: st.name
          , ix: s.ix + 1
          , m: Map.insert s.curKey s.ix s.m
          }
      )
      { curKey: "seed", ix: 0, m: Map.empty }
      stmts
  ).m

main :: Effect Unit
main = do
  let
    stmts =
      [ { name: "n0", runtimeHelpers: [ "h0a", "h0b" ], weight: 0.5 }
      , { name: "n1", runtimeHelpers: [ "h1" ], weight: 1.25 }
      , { name: "n2", runtimeHelpers: [ "h2" ], weight: 0.25 }
      , { name: "n3", runtimeHelpers: [ "h3a", "h3b" ], weight: 2.0 }
      ]
    kept = Set.fromFoldable [ 0, 2 ]
    pre = Set.singleton "pre"
    r1 = collectDirect kept pre stmts
    r2 = collectNestedExpr kept pre stmts
    r3 = collectNestedLet kept pre stmts
    r4 = collectMultiType pre stmts
    r5 = collectDualSets kept pre Set.empty stmts
    r6 = collectLinearStrMapKey stmts
  log ("direct=" <> show (A.fromFoldable r1))
  log ("nestedExpr=" <> show (A.fromFoldable r2))
  log ("nestedLet=" <> show r3.count <> ":" <> show (A.fromFoldable r3.items))
  log ("multi=" <> show r4.ix <> ":" <> show r4.score <> ":" <> show (A.fromFoldable r4.items))
  log ("dual=" <> show r5.ix <> ":" <> show (A.fromFoldable r5.a) <> ":" <> show (A.fromFoldable r5.b))
  log ("lsm=" <> show (Map.toUnfoldable r6 :: Array _))
`);

    const sources = collectSources();
    const expected = [
      'direct=["n0","n2","pre"]',
      'nestedExpr=["h0a","h0b","h2","pre"]',
      'nestedLet=4:["h0a","h0b","h2","pre"]',
      'multi=4:4.25:["p!!:2:2.0:21:n2","p:0:0.25:1:n0","pre","uncond:p!!!:3","uncond:p!:1"]',
      'dual=4:["init:n0","init_n0_n1:n2","pre"]:["0:init","1:init_n0","2:init_n0_n1","3:init_n0_n1_n2"]',
      'lsm=[(Tuple "n0" 1),(Tuple "n1" 2),(Tuple "n2" 3),(Tuple "seed" 0)]',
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
      assert.ok(mainRs.includes('__fl_bsi_'), `${mode}: expected __fl_bsi_ batch-set-insert scalarization in Main`);
      assert.ok(mainRs.includes('__fl_sm_'), `${mode}: expected __fl_sm_ linear string map scalarization in Main`);

      // Verify in collectDirect (its __vborrow companion or main body) that
      // the __fl_bsi_ push runs BEFORE __fl_acc_ix = __fl_nx_*
      const directStart = (() => {
        const vb = mainRs.indexOf('fn Main_collectDirect__vborrow(');
        if (vb >= 0) return vb;
        return mainRs.indexOf('fn Main_collectDirect(');
      })();
      assert.ok(directStart >= 0, `${mode}: missing Main_collectDirect`);
      const directBody = mainRs.slice(directStart, mainRs.indexOf('\n}\n', directStart));
      const bsiPushMatch = /__fl_bsi_\w+\.push\(/.exec(directBody);
      const ixAssignMatch = /__fl_(?:acc|r_\w+)_ix = __fl_nx_\d+;/.exec(directBody);
      assert.ok(bsiPushMatch && ixAssignMatch, `${mode}: expected both __fl_bsi_ push and ix assignment in:\n${directBody}`);
      assert.ok(bsiPushMatch.index < ixAssignMatch.index, `${mode}: __fl_bsi_ push must run BEFORE ix assignment in:\n${directBody}`);

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} execution failed:\n${run.stdout}\n${run.stderr}`);
      assert.equal(run.stdout.trim(), expected, `${mode} runtime mismatch:\n${run.stdout}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
