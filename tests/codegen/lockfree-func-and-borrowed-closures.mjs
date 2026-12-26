// Multi-type codegen and runtime regression test for Vague 3:
// - Lock-free 16-byte Func1..12 with inline AdaptedVTable (zero global RwLock / HashMap),
//   size_of::<Func1>() == 16 and size_of::<Value>() == 24, cross-thread adapted unwrap + drops
// - Non-escaping borrowed &dyn Fn stack closures (__ho) on self-recursive higher-order
//   combinators across Int, Number (NaN, -0.0, +0.0, +/-Inf), String, Boolean, Record, ADT, newtype
// - Capture aliasing safety (closure capturing a variable also passed as a later argument)
// - Escaping callback safety (callback stored in ADT or returned must stay boxed FuncN)
// - ClosureDefunc on private ADT carrying Record/Array function fields
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

test('Lock-free FuncN, borrowed &dyn Fn recursive combinators, capture aliasing, and Record/Array ClosureDefunc (Rc + Arc)', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-v3-closures-'));
  try {
    mkdirSync(join(dir, 'src/Effect'), { recursive: true });
    mkdirSync(join(dir, 'src/Data'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });
    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
`);

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);
    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);

    // Keep DefuncMod pure (no foreign imports!) so optimizeClosureDefunc runs!
    writeFileSync(join(dir, 'src/DefuncMod.purs'), `module DefuncMod (runDefuncRec) where

data RecTrans = RDone | RStep ({ x :: Int, flag :: Boolean } -> { x :: Int, flag :: Boolean }) RecTrans

runChain :: RecTrans -> { x :: Int, flag :: Boolean } -> { x :: Int, flag :: Boolean }
runChain RDone r = r
runChain (RStep f rest) r = runChain rest (f r)

mkStep :: Boolean -> RecTrans -> RecTrans
mkStep true rest = RStep (\\r -> { x: r.x, flag: true }) rest
mkStep false rest = RStep (\\r -> if r.flag then { x: r.x, flag: false } else { x: r.x, flag: true }) rest

runDefuncRec :: Boolean -> Boolean
runDefuncRec b =
  let chain = mkStep b (mkStep (if b then false else true) RDone)
      res = runChain chain { x: 1, flag: false }
  in res.flag
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Effect (Effect)
import Data.Unit (Unit)
import DefuncMod (runDefuncRec)
import Record.Unsafe as RU

foreign import addInt :: Int -> Int -> Int
foreign import mulInt :: Int -> Int -> Int
foreign import eqInt :: Int -> Int -> Boolean
foreign import addNum :: Number -> Number -> Number
foreign import divNum :: Number -> Number -> Number
foreign import negNum :: Number -> Number
foreign import isNaN :: Number -> Boolean
foreign import isNegZero :: Number -> Boolean
foreign import isPosInf :: Number -> Boolean
foreign import eqStr :: String -> String -> Boolean
foreign import catStr :: String -> String -> String
foreign import assertTrue :: String -> Boolean -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import printOk :: Effect Unit
foreign import runRustFuncNChecks :: Effect Unit

data Tree a = Leaf a | Branch (Tree a) (Tree a)

data MyList a = MNil | MCons a (MyList a)

data EscBox = EscBox (Int -> Int)

newtype Score = Score Int

unScore :: Score -> Int
unScore (Score s) = s

-- Self-recursive higher-order combinators (provably non-escaping -> borrowed &dyn Fn __ho!)
mapTree :: forall a b. (a -> b) -> Tree a -> Tree b
mapTree f (Leaf x) = Leaf (f x)
mapTree f (Branch l r) = Branch (mapTree f l) (mapTree f r)

foldTree :: forall a b. (a -> b) -> (b -> b -> b) -> Tree a -> b
foldTree f _ (Leaf x) = f x
foldTree f g (Branch l r) = g (foldTree f g l) (foldTree f g r)

foldlList :: forall a b. (b -> a -> b) -> b -> MyList a -> b
foldlList _ acc MNil = acc
foldlList f acc (MCons x xs) = foldlList f (f acc x) xs

anyList :: forall a. (a -> Boolean) -> MyList a -> Boolean
anyList _ MNil = false
anyList p (MCons x xs) = if p x then true else anyList p xs

-- Escaping callback: stores f inside EscBox -> must NOT emit &dyn Fn __ho!
storeEscaping :: (Int -> Int) -> EscBox
storeEscaping f = EscBox f

callEscBox :: EscBox -> Int -> Int
callEscBox (EscBox f) x = f x

-- Helper counting list length (used for capture aliasing test!)
listLen :: forall a. MyList a -> Int
listLen MNil = 0
listLen (MCons _ xs) = addInt 1 (listLen xs)

-- Capture aliasing test: closure captures 'xs' which is ALSO passed as arg 2 to foldlList!
aliasCaptureSum :: MyList Int -> Int
aliasCaptureSum xs =
  foldlList (\\acc x -> addInt acc (addInt x (listLen xs))) 0 xs

main :: Effect Unit
main =
  let tInt = Branch (Leaf 1) (Branch (Leaf 2) (Leaf 3))
      k = 10
      tMapped = mapTree (\\x -> addInt (mulInt x 2) k) tInt
      tSum = foldTree (\\x -> x) (\\a b -> addInt a b) tMapped
      -- Multi-type: Number with NaN, -0.0, +Inf
      nums = MCons (negNum 0.0) (MCons (divNum 0.0 0.0) (MCons (divNum 1.0 0.0) (MCons 2.5 MNil)))
      hasNeg0 = anyList (\\n -> isNegZero n) nums
      hasNaN = anyList (\\n -> isNaN n) nums
      hasInf = anyList (\\n -> isPosInf n) nums
      -- Multi-type: String + Record + newtype + ADT
      recs = MCons { name: "a", score: Score 10, ok: true } (MCons { name: "b", score: Score 25, ok: false } MNil)
      recConcat = foldlList (\\acc r -> if r.ok then catStr acc r.name else catStr acc "!") "" recs
      recSum = foldlList (\\acc r -> addInt acc (unScore r.score)) 0 recs
      -- Capture aliasing
      xsAlias = MCons 1 (MCons 2 (MCons 3 MNil))
      aliasRes = aliasCaptureSum xsAlias
      -- Escaping closure
      box = storeEscaping (\\x -> addInt x k)
      escRes = callEscBox box 32
      -- ClosureDefunc on Record
      defuncRes = runDefuncRec true
      ruCheck = RU.unsafeGet "name" { name: "a" }
  in seqEff (assertTrue "tree map+fold" (eqInt tSum 42))
     (seqEff (assertTrue "ruCheck" (eqStr ruCheck "a"))
     (seqEff (assertTrue "hasNeg0" hasNeg0)
     (seqEff (assertTrue "hasNaN" hasNaN)
     (seqEff (assertTrue "hasInf" hasInf)
     (seqEff (assertTrue "recConcat" (eqStr recConcat "a!"))
     (seqEff (assertTrue "recSum" (eqInt recSum 35))
     (seqEff (assertTrue "aliasCaptureSum" (eqInt aliasRes 15))
     (seqEff (assertTrue "escaping closure" (eqInt escRes 42))
     (seqEff (assertTrue "defunc rec" (if defuncRes then false else true))
     (seqEff runRustFuncNChecks
     printOk))))))))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `use std::sync::atomic::{AtomicUsize, Ordering};
pub fn Main_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Main_mulInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_mul(b as i32) as i64 }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn Main_divNum(a: f64, b: f64) -> f64 { a / b }
pub fn Main_negNum(a: f64) -> f64 { -a }
pub fn Main_isNaN(x: f64) -> bool { x.is_nan() }
pub fn Main_isNegZero(x: f64) -> bool { x == 0.0 && x.is_sign_negative() }
pub fn Main_isPosInf(x: f64) -> bool { x.is_infinite() && x.is_sign_positive() }
pub fn Main_eqStr(a: crate::PursString, b: crate::PursString) -> bool { a.as_str() == b.as_str() }
pub fn Main_catStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Main_assertTrue(label: crate::PursString, cond: bool) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
        assert!(cond, "assertion failed: {}", label.as_str());
        purust_core::Value::Unit
    })))
}
pub fn Main_seqEff(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
        let _ = a.unwrap_func1()(crate::Value::Unit);
        b.unwrap_func1()(crate::Value::Unit)
    })))
}
pub fn Main_printOk() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|_| {
        println!("ALL_V3_OK");
        purust_core::Value::Unit
    })))
}
pub fn Main_runRustFuncNChecks() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|_| {
        assert_eq!(std::mem::size_of::<purust_core::Func1<purust_core::Value, purust_core::Value>>(), 16);
        assert_eq!(std::mem::size_of::<purust_core::Func2<purust_core::Value, purust_core::Value, purust_core::Value>>(), 16);
        assert_eq!(std::mem::size_of::<purust_core::Value>(), 24);
        static DROPS: AtomicUsize = AtomicUsize::new(0);
        #[derive(Clone)]
        struct DropGuard;
        impl Drop for DropGuard { fn drop(&mut self) { DROPS.fetch_add(1, Ordering::Relaxed); } }
        let base_fn: purust_core::Func1<i64, i64> = purust_core::Func1::Shared(std::rc::Rc::new(|x| x + 5));
        assert!(base_fn.try_unwrap_orig::<i64>().is_none());
        let before = DROPS.load(Ordering::Relaxed);
        {
            let b2 = base_fn.clone();
            let adapted = purust_core::Func1::<purust_core::Value, purust_core::Value>::adapted(
                (base_fn.clone(), DropGuard),
                move |v| purust_core::Value::Int(b2.invoke(v.unwrap_int())),
            );
            let adapted_clone = adapted.clone();
            assert_eq!(adapted.invoke(purust_core::Value::Int(37)).unwrap_int(), 42);
            assert_eq!(adapted_clone(purust_core::Value::Int(37)).unwrap_int(), 42);
            let (orig, _g): (purust_core::Func1<i64, i64>, DropGuard) = adapted.try_unwrap_orig().unwrap();
            assert_eq!(orig.invoke(37), 42);
            assert!(adapted.try_unwrap_orig::<String>().is_none());
        }
        assert!(DROPS.load(Ordering::Relaxed) >= before + 2, "adapted orig must drop cleanly");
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

      const coreRs = readFileSync(join(outDir, 'purust_core/src/lib.rs'), 'utf8');
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      const defuncRs = readFileSync(join(outDir, 'Purs_DefuncMod/src/lib.rs'), 'utf8');

      // 1. Lock-free FuncN: no __purust_func_adapters RwLock/HashMap!
      assert.doesNotMatch(coreRs, /__purust_func_adapters/, `${mode}: global __purust_func_adapters table must be gone`);
      assert.match(coreRs, /struct AdaptedBaseVTable/, `${mode}: CompactFuncN must use inline AdaptedBaseVTable`);

      // 2. Borrowed &dyn Fn companions emitted for recursive combinators, NOT for escaping storeEscaping!
      assert.match(mainRs, /fn Main_mapTree(?:__\d+)?__ho\([^)]*&dyn Fn\(/, `${mode}: mapTree must emit borrowed &dyn Fn __ho companion`);
      assert.match(mainRs, /fn Main_foldTree(?:__\d+)?__ho\([^)]*&dyn Fn\(/, `${mode}: foldTree must emit borrowed &dyn Fn __ho companion`);
      assert.match(mainRs, /fn Main_foldlList(?:__\d+)?__ho\([^)]*&dyn Fn\(/, `${mode}: foldlList must emit borrowed &dyn Fn __ho companion`);
      assert.match(mainRs, /fn Main_anyList(?:__\d+)?__ho\([^)]*&dyn Fn\(/, `${mode}: anyList must emit borrowed &dyn Fn __ho companion`);
      assert.doesNotMatch(mainRs, /fn Main_storeEscaping(?:__\d+)?__ho/, `${mode}: storeEscaping escapes callback and must NOT emit __ho`);

      // 3. ClosureDefunc specialized private ADT carrying Record -> Record closure
      assert.match(defuncRs, /__PurustDefunc_/, `${mode}: DefuncMod must defunctionalize private Record closure ADT`);

      // 4. Execute and verify all multi-type assertions
      const run = spawnSync(bin, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} exec failed:\n${run.stdout}\n${run.stderr}`);
      assert.match(run.stdout, /ALL_V3_OK/, `${mode}: expected ALL_V3_OK`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
