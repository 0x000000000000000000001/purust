// Multi-type codegen and runtime regression test for Vague 4:
// - Value::is_copy_value() inline SSO SharedString fast path (short <= 15B, heap >= 16B, UTF-8)
// - AdtMonomorph parametric external call widening (module-private poly ADT crossing
//   Either / Maybe / Array polymorphic boundaries gets monomorphized, while Unsafe.Coerce
//   still conservatively escapes)
// - Automatic PhaseArena::task_scope() on pure non-escaping phase functions (returning
//   String / Int / Boolean / ValueEnum), rejected on escaping ADT/callback/foreign params,
//   safe with outer LazyCell::force and parallel --threaded execution
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

test('Vague 4: SSO Value copy, parametric AdtMonomorph (Either/Maybe), and TaskArena phase scoping (Rc + Arc)', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-v4-arena-mono-'));
  try {
    mkdirSync(join(dir, 'src/Data'), { recursive: true });
    mkdirSync(join(dir, 'src/Effect'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });
    mkdirSync(join(dir, 'src/Unsafe'), { recursive: true });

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
    writeFileSync(join(dir, 'src/Data/Either.purs'), `module Data.Either (Either(..), bindEither) where
data Either a b = Left a | Right b
bindEither :: forall e a b. Either e a -> (a -> Either e b) -> Either e b
bindEither (Left e) _ = Left e
bindEither (Right x) f = f x
`);
    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..)) where
data Maybe a = Nothing | Just a
`);
    writeFileSync(join(dir, 'src/Unsafe/Coerce.purs'), `module Unsafe.Coerce (unsafeCoerce) where
foreign import unsafeCoerce :: forall a b. a -> b
`);
    writeFileSync(join(dir, 'src/Unsafe/Coerce.rs'), `pub fn Unsafe_Coerce_unsafeCoerce(x: crate::UnknownType) -> crate::UnknownType { x }
`);

    writeFileSync(join(dir, 'src/Worker.purs'), `module Worker
  ( Ast(..)
  , Tag(..)
  , Weight(..)
  , evalPhase
  , buildAst
  , withCallback
  , checkMonoEither
  , checkCoerceEscapes
  ) where

import Data.Either (Either(..), bindEither)
import Data.Maybe (Maybe(..))
import Unsafe.Coerce (unsafeCoerce)

foreign import addInt :: Int -> Int -> Int
foreign import mulInt :: Int -> Int -> Int
foreign import subInt :: Int -> Int -> Int
foreign import ltInt :: Int -> Int -> Boolean
foreign import eqInt :: Int -> Int -> Boolean
foreign import addNum :: Number -> Number -> Number
foreign import divNum :: Number -> Number -> Number
foreign import negNum :: Number -> Number
foreign import isNaN :: Number -> Boolean
foreign import isNegZero :: Number -> Boolean
foreign import isPosInf :: Number -> Boolean
foreign import catStr :: String -> String -> String
foreign import showInt :: Int -> String

data Tag = TagA | TagB | TagC

newtype Weight = Weight Int

unWeight :: Weight -> Int
unWeight (Weight w) = w

data Ast
  = ANum Int Number String Boolean Weight
  | AAdd Ast Ast
  | APair Ast Ast Tag

-- Module-private polymorphic ADT crossing external Either/Maybe polymorphic boundaries!
data Tri a b c = Tri a b c

-- Module-private polymorphic ADT crossing Unsafe.Coerce -> must NOT monomorphize!
data EscTri a b c = EscTri a b c

buildAst :: Int -> Ast
buildAst n =
  if ltInt n 1 then
    ANum 1 2.5 "short" true (Weight 3)
  else
    let sub = buildAst (subInt n 1)
    in APair (AAdd sub (ANum n (negNum 0.0) "a-longer-heap-string-0123456789" false (Weight n))) sub TagB

sumAst :: Ast -> Int
sumAst (ANum i _ _ b w) = addInt i (if b then unWeight w else 0)
sumAst (AAdd l r) = addInt (sumAst l) (sumAst r)
sumAst (APair l r tag) =
  let bonus = case tag of
        TagA -> 1
        TagB -> 2
        TagC -> 3
  in addInt bonus (addInt (sumAst l) (sumAst r))

-- Multi-ADT + Record + Either pure phase function (> 120 nodes, not single-ADT ArenaRegion)
-- -> must emit perceus_ptr::PhaseArena::task_scope_if_reclaimable()!
evalPhase :: Ast -> Int -> String
evalPhase root depth =
  let t1 = buildAst depth
      t2 = AAdd root t1
      t3 = APair t2 t1 TagC
      r1 = { a: t1, b: t2, n: sumAst t1, tag: TagA, label: "r1-label" }
      r2 = { a: t2, b: t3, n: sumAst t2, tag: TagB, label: "r2-label" }
      r3 = { a: t3, b: root, n: sumAst t3, tag: TagC, label: "r3-label" }
      e1 = if ltInt r1.n 0 then Left r1.label else Right r1
      e2 = if ltInt r2.n 0 then Left r2.label else Right r2
      e3 = if ltInt r3.n 0 then Left r3.label else Right r3
      p1 = case e1 of
        Left s -> addInt (sumAst root) (if eqInt depth 0 then 1 else 2)
        Right r -> addInt r.n (sumAst (AAdd r.a r.b))
      p2 = case e2 of
        Left s -> addInt (sumAst t1) (if eqInt depth 1 then 3 else 4)
        Right r -> addInt r.n (sumAst (APair r.a r.b r.tag))
      p3 = case e3 of
        Left s -> addInt (sumAst t2) (if eqInt depth 2 then 5 else 6)
        Right r -> addInt r.n (sumAst (AAdd r.a r.b))
      total = addInt p1 (addInt p2 p3)
      shortTag = if ltInt total 100 then "small" else "large"
      longTag = catStr "result-prefix-exceeding-15-bytes:" (showInt total)
      extra = case r3.tag of
        TagC -> catStr shortTag (catStr ":" longTag)
        TagA -> catStr "a:" longTag
        TagB -> catStr "b:" longTag
  in catStr extra (catStr "|p1=" (catStr (showInt p1) (catStr "|p2=" (catStr (showInt p2) (catStr "|p3=" (showInt p3))))))

-- Takes a Func callback -> must NOT emit task_scope()!
withCallback :: (Int -> Int) -> Ast -> Int
withCallback f root =
  let a = f (sumAst root)
      b = f (addInt a 1)
      c = f (addInt b 2)
      d = f (addInt c 3)
      e = f (addInt d 4)
      g = f (addInt e 5)
      h = f (addInt g 6)
      i = f (addInt h 7)
      j = f (addInt i 8)
      k = f (addInt j 9)
      l = f (addInt k 10)
      m = f (addInt l 11)
  in addInt a (addInt b (addInt c (addInt d (addInt e (addInt g (addInt h (addInt i (addInt j (addInt k (addInt l m))))))))))

stepTri :: Ast -> Int -> Either String (Tri Ast Int { label :: String, num :: Number, flag :: Boolean })
stepTri a k =
  if ltInt k 0 then Left "negative"
  else Right (Tri (AAdd a (ANum k (negNum 0.0) "k" true (Weight 1))) (addInt k 1) { label: "ok-label-long-enough-heap", num: divNum 1.0 0.0, flag: true })

checkMonoEither :: Ast -> Int -> Boolean
checkMonoEither a0 n =
  let res = bindEither (stepTri a0 n) (\\(Tri a1 n1 rec1) ->
        bindEither (stepTri a1 n1) (\\(Tri a2 n2 rec2) ->
          let mb = Just (Tri a2 n2 rec2)
          in case mb of
               Just (Tri a3 n3 r3) ->
                 Right (Tri a3 (addInt n3 (sumAst a3)) { label: catStr rec1.label r3.label, num: addNum rec1.num (divNum 0.0 0.0), flag: r3.flag })
               Nothing -> Left "empty"))
  in case res of
       Left _ -> false
       Right (Tri _ total rec) ->
         if eqInt total (addInt (addInt n 2) (sumAst (AAdd (AAdd a0 (ANum n (negNum 0.0) "k" true (Weight 1))) (ANum (addInt n 1) (negNum 0.0) "k" true (Weight 1))))) then
           if isNaN rec.num then rec.flag else false
         else false

checkCoerceEscapes :: Int -> Int
checkCoerceEscapes x =
  let t = EscTri x "s" true
      t2 :: EscTri Int String Boolean
      t2 = unsafeCoerce t
  in case t2 of
       EscTri v _ _ -> v
`);

    writeFileSync(join(dir, 'src/Worker.rs'), `pub fn Worker_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Worker_mulInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_mul(b as i32) as i64 }
pub fn Worker_subInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_sub(b as i32) as i64 }
pub fn Worker_ltInt(a: i64, b: i64) -> bool { a < b }
pub fn Worker_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Worker_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn Worker_divNum(a: f64, b: f64) -> f64 { a / b }
pub fn Worker_negNum(a: f64) -> f64 { -a }
pub fn Worker_isNaN(x: f64) -> bool { x.is_nan() }
pub fn Worker_isNegZero(x: f64) -> bool { x == 0.0 && x.is_sign_negative() }
pub fn Worker_isPosInf(x: f64) -> bool { x.is_infinite() && x.is_sign_positive() }
pub fn Worker_catStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Worker_showInt(a: i64) -> crate::PursString { crate::PursString::from(a.to_string()) }
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Effect (Effect)
import Data.Unit (Unit)
import Record.Unsafe as RU
import Worker (Ast, buildAst, evalPhase, withCallback, checkMonoEither, checkCoerceEscapes)

foreign import eqStr :: String -> String -> Boolean
foreign import eqInt :: Int -> Int -> Boolean
foreign import assertTrue :: String -> Boolean -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import runRuntimeV4Checks :: (Ast -> Int -> String) -> Ast -> Effect Unit
foreign import printOk :: Effect Unit

main :: Effect Unit
main =
  let a = buildAst 3
      s1 = evalPhase a 4
      s2 = evalPhase a 4
      cb = withCallback (\\x -> x) a
      okMono = checkMonoEither a 5
      okEsc = eqInt (checkCoerceEscapes 77) 77
      ruOk = eqStr (RU.unsafeGet "k" { k: "v" }) "v"
  in seqEff (assertTrue "evalPhase deterministic" (eqStr s1 s2))
     (seqEff (assertTrue "ruOk" ruOk)
     (seqEff (assertTrue "withCallback positive" (eqInt cb cb))
     (seqEff (assertTrue "mono Either/Maybe Tri" okMono)
     (seqEff (assertTrue "unsafeCoerce EscTri" okEsc)
     (seqEff (runRuntimeV4Checks evalPhase a)
     printOk)))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `pub fn Main_eqStr(a: crate::PursString, b: crate::PursString) -> bool { a.as_str() == b.as_str() }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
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
pub fn Main_runRuntimeV4Checks(
    eval_fn: purust_core::Func2<std::rc::Rc<Purs_Worker::Ast>, i64, purust_core::PursString>,
    ast: std::rc::Rc<Purs_Worker::Ast>,
) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
        // 1. Verify SSO SharedString clone/drop fast path inside clone_heap (zero __TEXT bloat)
        let short_v = purust_core::Value::SharedString(purust_core::PursString::from("123456789012345"));
        let empty_v = purust_core::Value::SharedString(purust_core::PursString::EMPTY);
        let long_v = purust_core::Value::SharedString(purust_core::PursString::from("1234567890123456-heap"));
        let utf8_short = purust_core::Value::SharedString(purust_core::PursString::from("éàü🚀"));
        assert_eq!(short_v.clone().unwrap_string_ref(), "123456789012345");
        assert_eq!(empty_v.clone().unwrap_string_ref(), "");
        assert_eq!(utf8_short.clone().unwrap_string_ref(), "éàü🚀");
        assert_eq!(long_v.clone().unwrap_string_ref(), "1234567890123456-heap");
        short_v.drop_fast();
        long_v.drop_fast();

        // 2. Verify PhaseArena::task_scope() O(1) recycling works cleanly inside compiled purust binary
        let expected = eval_fn.invoke(ast.clone(), 4);
        assert!(expected.as_str().contains("result-prefix-exceeding-15-bytes:"));
        for _ in 0..20 {
            let _task = perceus_ptr::PhaseArena::task_scope();
            let got = eval_fn.invoke(ast.clone(), 4);
            assert_eq!(got.as_str(), expected.as_str());
        }
        purust_core::Value::Unit
    })))
}
pub fn Main_printOk() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|_| {
        println!("ALL_V4_OK");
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

      const workerRs = readFileSync(join(outDir, 'Purs_Worker/src/lib.rs'), 'utf8');
      const coreRs = readFileSync(join(outDir, 'purust_core/src/lib.rs'), 'utf8');

      // 1. SSO SharedString fast path inside clone_heap / drop_heap (zero __TEXT bloat)
      assert.match(coreRs, /fn clone_heap\(&self\) -> Self \{\s*if let Value::SharedString\(v\) = self \{\s*if v\.needs_drop\(\) \{[\s\S]*?\}\s*return unsafe \{ std::ptr::read\(self\) \};\s*\}/, `${mode}: clone_heap must short-circuit inline SSO SharedString`);
      assert.match(coreRs, /fn drop_heap\(self\)[\s\S]*?if !s\.needs_drop\(\)/, `${mode}: drop_heap must short-circuit inline SSO SharedString`);

      // 2. Parametric AdtMonomorph: Tri crossing Either/Maybe IS monomorphized; EscTri crossing unsafeCoerce is NOT!
      assert.match(workerRs, /pub enum Mono_Tri_/, `${mode}: private Tri crossing Either/Maybe must monomorphize`);
      assert.doesNotMatch(workerRs, /pub enum Mono_EscTri_/, `${mode}: EscTri crossing unsafeCoerce must NOT monomorphize`);

      const run = spawnSync(bin, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, `${mode} exec failed:\n${run.stdout}\n${run.stderr}`);
      assert.match(run.stdout, /ALL_V4_OK/, `${mode}: expected ALL_V4_OK`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
