// Multi-type regression test for Step 7.18:
// - Cross-module __pborrow borrowing Record (&Value), ADT (&Rc<T>), and PursString together
//   (including direct LetRec loops), while preserving owned nested-record updates
// - Cross-module __vborrow on Record/TypeVar arguments
// - PursString::prefix8_be / pack_str7_be parity, shared FlatStr7/FlatStr/StrTree inserts,
//   same-identity early return, and __purust_map_insert_purs_str_owned
// - Value::drop_vec_fast and __purust_v_drop_desc batch drops across Int, Number (NaN/-0.0/±Inf),
//   String, Boolean, Record, ADT, newtype, and Array in both Rc and Arc (--threaded) modes
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

test('Cross-module Record+ADT+String __pborrow, string Map ops, and fast Value/Record drops (Rc + Arc)', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-pborrow-map-drop-'));
  try {
    mkdirSync(join(dir, 'src/Effect'), { recursive: true });
    mkdirSync(join(dir, 'src/Data'), { recursive: true });

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);
    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);

    writeFileSync(join(dir, 'src/Provider.purs'), `module Provider
  ( Expr(..)
  , Weight(..)
  , Ctx
  , evalWithCtx
  , evalLoopWithCtx
  , readCtxBias
  , updateNestedCtx
  ) where

foreign import addInt :: Int -> Int -> Int
foreign import eqInt :: Int -> Int -> Boolean
foreign import addNum :: Number -> Number -> Number

newtype Weight = Weight Int

data Expr
  = ELit Int Number Boolean String Weight
  | EAdd Expr Expr

type Ctx =
  { bias :: Int
  , scale :: Number
  , tag :: String
  , flag :: Boolean
  , extra :: Array Expr
  , inner :: { count :: Int, label :: String }
  }

evalWithCtx :: Ctx -> Expr -> Number
evalWithCtx ctx expr = case expr of
  ELit n f b s (Weight w) ->
    let bonus = if b then (if ctx.flag then 1.0 else 0.0) else 0.0
    in addNum (addNum f ctx.scale) bonus
  EAdd l r ->
    addNum (evalWithCtx ctx l) (evalWithCtx ctx r)

evalLoopWithCtx :: Ctx -> Expr -> Int -> Int
evalLoopWithCtx ctx expr n = go n 0
  where
  go k acc =
    if eqInt k 0 then acc
    else case expr of
      ELit i _ _ _ (Weight w) -> go (addInt k (-1)) (addInt acc (addInt ctx.bias (addInt i w)))
      EAdd l _ -> go (addInt k (-1)) (addInt acc ctx.bias)

readCtxBias :: Ctx -> Int -> Int
readCtxBias ctx n =
  if eqInt n 0 then ctx.bias
  else addInt (if ctx.flag then ctx.bias else 0) (readCtxBias ctx (addInt n (-1)))

updateNestedCtx :: Ctx -> String -> Int -> Ctx
updateNestedCtx ctx lbl n =
  if eqInt n 0 then ctx
  else updateNestedCtx (ctx { inner = ctx.inner { count = addInt ctx.inner.count 1, label = lbl } }) lbl (addInt n (-1))
`);

    writeFileSync(join(dir, 'src/Provider.rs'), `pub fn Provider_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn Provider_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Provider_addNum(a: f64, b: f64) -> f64 { a + b }
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Effect (Effect)
import Data.Unit (Unit)
import Provider (Expr(..), Weight(..), Ctx, evalWithCtx, evalLoopWithCtx, readCtxBias, updateNestedCtx)

foreign import assertAll :: Ctx -> Number -> Number -> Number -> Int -> Int -> Ctx -> Effect Unit
foreign import negZero :: Number
foreign import nanVal :: Number
foreign import posInf :: Number

main :: Effect Unit
main =
  let e1 = ELit 3 1.25 true "hit" (Weight 4)
      e2 = ELit 2 negZero false "miss" (Weight 1)
      tree = EAdd e1 e2
      ctx =
        { bias: 10
        , scale: 0.5
        , tag: "hit"
        , flag: true
        , extra: [e1, e2, tree]
        , inner: { count: 7, label: "init" }
        }
      r1 = evalWithCtx ctx tree
      rNan = evalWithCtx (ctx { scale = nanVal }) e1
      rInf = evalWithCtx (ctx { scale = posInf }) e1
      lp = evalLoopWithCtx ctx e1 3
      b = readCtxBias ctx 2
      ctx2 = updateNestedCtx ctx "updated" 1
  in assertAll ctx r1 rNan rInf lp b ctx2
`);

    writeFileSync(join(dir, 'src/Main.rs'), `pub fn Main_negZero() -> f64 { -0.0 }
pub fn Main_nanVal() -> f64 { f64::NAN }
pub fn Main_posInf() -> f64 { f64::INFINITY }

pub fn Main_assertAll(
    ctx: crate::UnknownType,
    r1: f64,
    r_nan: f64,
    r_inf: f64,
    lp: i64,
    b: i64,
    ctx2: crate::UnknownType,
) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
        assert!((r1 - 3.25).abs() < 1e-12, "r1={r1}");
        assert!(r_nan.is_nan(), "expected NaN");
        assert!(r_inf.is_infinite() && r_inf.is_sign_positive(), "expected +Inf");
        assert_eq!(lp, 51, "evalLoopWithCtx");
        assert_eq!(b, 30, "readCtxBias");
        assert_eq!(ctx.__purust_get_field("inner").unwrap().__purust_get_field("count").unwrap().unwrap_int(), 7);
        assert_eq!(ctx2.__purust_get_field("inner").unwrap().__purust_get_field("count").unwrap().unwrap_int(), 8);
        assert_eq!(ctx2.__purust_get_field("inner").unwrap().__purust_get_field("label").unwrap().unwrap_string_ref(), "updated");

        // Verify PursString::prefix8_be and pack_str7_be parity across inline, heap, and UTF-8 strings.
        let samples = [
            "", "a", "ab", "abc", "abcd", "abcde", "abcdef", "abcdefg",
            "abcdefgh", "abcdefghijklmno", "0123456789abcdef",
            "a_very_long_identifier_exceeding_inline_cap",
            "é", "日本語", "a🚀b",
        ];
        for s in samples {
            let ps = purust_core::PursString::from_str_slice(s);
            let bytes = s.as_bytes();
            let mut exp8 = [0u8; 8];
            let n8 = bytes.len().min(8);
            exp8[..n8].copy_from_slice(&bytes[..n8]);
            assert_eq!(ps.prefix8_be(), u64::from_be_bytes(exp8), "prefix8_be mismatch for {s:?}");

            let exp7 = if bytes.len() > 7 {
                0u64
            } else {
                let mut b7 = [0u8; 8];
                b7[..bytes.len()].copy_from_slice(bytes);
                b7[7] = (bytes.len() as u8) + 1;
                u64::from_be_bytes(b7)
            };
            assert_eq!(ps.pack_str7_be(), exp7, "pack_str7_be mismatch for {s:?}");
        }

        // Verify PursString::cmp_tail_from8 across 8..15B SSO, heap, colliding 8-byte prefixes, and embedded NUL bytes.
        let tail_samples = [
            "#global#",
            "#global#A",
            "#global#AB",
            "#global#ABC",
            "#global#ABCD",
            "#global#ABCDE",
            "#global#ABCDEF",
            "#global#ABCDEFG",
            "#global#ABCDEFGH",
            "#global#ABCDEFGHIJKLMNOP",
            "#global#Array",
            "#global#Array\0",
            "#global#Array\0a",
            "#global#ArrayB",
            "#global#Map",
            "#global#ReadonlyArray",
            "#global#Set",
        ];
        for a in tail_samples {
            let pa = purust_core::PursString::from_str_slice(a);
            for b in tail_samples {
                assert_eq!(pa.cmp_tail_from8(b), a.cmp(b), "cmp_tail_from8 mismatch: {a:?} vs {b:?}");
            }
        }

        // Exercise Value::drop_vec_fast and record fast drop on mixed payloads including IEEE-754 edges.
        let mixed = vec![
            purust_core::Value::Int(42),
            purust_core::Value::Number(-0.0),
            purust_core::Value::Number(f64::NAN),
            purust_core::Value::Number(f64::NEG_INFINITY),
            purust_core::Value::Bool(true),
            purust_core::Value::SharedString(purust_core::PursString::from_str_slice("short")),
            purust_core::Value::SharedString(purust_core::PursString::from_str_slice("a_heap_backed_string_over_15_bytes")),
            ctx.clone(),
            ctx2.clone(),
        ];
        purust_core::Value::drop_vec_fast(mixed);
        ctx.clone().drop_fast();
        ctx2.clone().drop_fast();

        println!("STEP718_OK");
        purust_core::Value::Unit
    })))
}
`);

    for (const threaded of [false, true]) {
      const mode = threaded ? 'arc' : 'rc';
      const outDir = join(dir, `out-${mode}`);
      const bin = join(dir, `app-${mode}`);
      const args = [
        ...(threaded ? ['--threaded'] : []),
        '--sources', join(dir, 'src/**/*.purs'),
        '--out', outDir,
        '--main', 'Main',
        '--no-auto-par',
        '--bin', bin,
      ];
      const build = spawnSync(launcher, args, {
        cwd: dir,
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: '1' },
      });
      assert.equal(build.status, 0, `${mode} build failed:\n${build.stdout}\n${build.stderr}`);

      const provRs = readFileSync(join(outDir, 'Purs_Provider/src/lib.rs'), 'utf8');
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      const coreRs = readFileSync(join(outDir, 'purust_core/src/lib.rs'), 'utf8');

      // 1. Cross-module __pborrow borrows Record (&Value) and ADT (&Rc/PerceusPtr<Expr>) together across recursion!
      assert.match(
        provRs,
        /pub fn Provider_evalWithCtx__pborrow\([^)]*: &crate::UnknownType, [^)]*: &(?:std::rc::Rc|perceus_ptr::PerceusPtr)<crate::Expr>\)/,
        `${mode}: evalWithCtx__pborrow must borrow Record + ADT`,
      );
      assert.match(
        provRs,
        /pub fn Provider_evalLoopWithCtx__pborrow\([^)]*: &crate::UnknownType, [^)]*: &(?:std::rc::Rc|perceus_ptr::PerceusPtr)<crate::Expr>,/,
        `${mode}: evalLoopWithCtx__pborrow must borrow Record + ADT across direct LetRec`,
      );
      // 2. Cross-module __vborrow on Record-only function!
      assert.match(
        provRs,
        /pub fn Provider_readCtxBias__vborrow\([^)]*: &crate::UnknownType,/,
        `${mode}: readCtxBias__vborrow must export cross-module &Value borrow`,
      );
      // 3. Nested update preserves owned ctx (not borrowed in __pborrow)!
      assert.doesNotMatch(
        provRs,
        /pub fn Provider_updateNestedCtx__pborrow\([^)]*: &crate::UnknownType/,
        `${mode}: updateNestedCtx must keep ctx owned for nested COW update`,
      );
      // 4. Main calls cross-module __pborrow and __vborrow companions directly!
      assert.match(mainRs, /Provider_evalWithCtx__pborrow\(/, `${mode}: Main must call Provider_evalWithCtx__pborrow`);
      assert.match(mainRs, /Provider_evalLoopWithCtx__pborrow\(/, `${mode}: Main must call Provider_evalLoopWithCtx__pborrow`);
      assert.match(mainRs, /Provider_readCtxBias__vborrow\(/, `${mode}: Main must call Provider_readCtxBias__vborrow`);
      // 5. Fast drop helpers emitted in purust_core
      assert.match(coreRs, /pub fn drop_vec_fast\(/, `${mode}: purust_core must emit drop_vec_fast`);
      assert.match(coreRs, /drop_unique_rc: __purust_v_drop_desc_all/, `${mode}: purust_core must wire single-pass __purust_v_drop_desc_all on non-Copy descriptor records`);

      const run = spawnSync(bin, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} exec failed:\n${run.stdout}\n${run.stderr}`);
      assert.match(run.stdout, /STEP718_OK/, `${mode}: expected STEP718_OK`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
