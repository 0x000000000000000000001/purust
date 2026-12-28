#!/usr/bin/env node
// Miri UB, strict-provenance, aliasing (Stacked + Tree Borrows), data-race, and leak verification
// across:
//   1. runtime/perceus_ptr (local + --features threaded)
//   2. Unmodified Purust-generated binary workspace covering core unsafe runtime & codegen
//      (FuncNRepr, PursStringRepr, StackStr/SmallStr/InlineStrArray, RecordDescRuntime,
//       PerceusAdt reuse, PhaseArena/task_scope/LazyCell unwind, STCell, fast_exn, purust_par)
//   3. Unmodified Purust-generated binary workspace exercising real purust-* library FFI
//      (STArray/PurustSTBuf aliasing & freeze/thaw, STRef, Data.Map, Data.String, Record.Builder,
//       Data.Lazy, Effect.Exception nested unwind, Data.Array sort/zipWith) when sibling ports exist.
import assert from 'node:assert/strict';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const WORKSPACE_ROOT = resolve(ROOT, '..');
const LAUNCHER = join(ROOT, 'bin/purust');
const REQUIRE_LIBS = process.argv.includes('--require-libs');
const SKIP_LIBS = process.argv.includes('--skip-libs');
const CARGO_JOBS = process.env.CARGO_BUILD_JOBS || '2';

const MIRI_MODES = [
  { label: 'Stacked Borrows + Strict Provenance', flags: '-Zmiri-disable-isolation -Zmiri-strict-provenance' },
  { label: 'Tree Borrows + Strict Provenance', flags: '-Zmiri-disable-isolation -Zmiri-tree-borrows -Zmiri-strict-provenance' },
];

function runChecked(cmd, args, opts = {}) {
  const res = spawnSync(cmd, args, {
    encoding: 'utf8',
    maxBuffer: 32 * 1024 * 1024,
    ...opts,
  });
  if (res.status !== 0) {
    const out = (res.stdout || '').slice(-4000);
    const err = (res.stderr || '').slice(-4000);
    throw new Error(
      `Command failed (exit ${res.status}): ${cmd} ${args.join(' ')}\n` +
      (out ? `--- STDOUT ---\n${out}\n` : '') +
      (err ? `--- STDERR ---\n${err}\n` : '')
    );
  }
  return res;
}

let MIRI_PREFIX = ['+nightly', 'miri'];

function checkMiriInstalled() {
  let res = spawnSync('cargo', [...MIRI_PREFIX, '--version'], { encoding: 'utf8' });
  if (res.status !== 0) {
    res = spawnSync('cargo', ['miri', '--version'], { encoding: 'utf8' });
    if (res.status === 0) {
      MIRI_PREFIX = ['miri'];
    } else {
      console.error(
        'Miri is not available. Install it with:\n' +
        '  rustup toolchain install nightly --component miri --component rust-src'
      );
      process.exit(1);
    }
  }
  console.log(`[miri] using ${res.stdout.trim()}`);
}

function runPerceusPtrSuite() {
  const manifest = join(ROOT, 'runtime/perceus_ptr/Cargo.toml');
  for (const threaded of [false, true]) {
    const featLabel = threaded ? 'threaded' : 'local';
    for (const mode of [
      { label: 'Stacked Borrows + Strict Provenance', flags: '-Zmiri-strict-provenance' },
      { label: 'Tree Borrows + Strict Provenance', flags: '-Zmiri-tree-borrows -Zmiri-strict-provenance' },
    ]) {
      console.log(`[miri] perceus_ptr (${featLabel}) - ${mode.label}`);
      const args = [...MIRI_PREFIX, 'test', '--manifest-path', manifest];
      if (threaded) args.push('--features', 'threaded');
      runChecked('cargo', args, {
        cwd: ROOT,
        env: { ...process.env, CARGO_BUILD_JOBS: CARGO_JOBS, MIRIFLAGS: mode.flags },
        timeout: 300000,
      });
    }
  }
}

function compileWithPurust(cwd, outDir, sourceGlobs, threaded) {
  const args = [
    '--main', 'Main',
    '--no-daemon',
    '--no-cache',
    '--rust-only',
    '--output', outDir,
    ...(threaded ? ['--threaded'] : []),
  ];
  for (const g of sourceGlobs) {
    args.push('--sources', g);
  }
  const env = { ...process.env };
  if (!existsSync(join(ROOT, 'bin/purust-native'))) {
    env.PURUST_JS = '1';
  }
  runChecked(LAUNCHER, args, { cwd, env, timeout: 180000 });
}

function runGeneratedCoreSuite() {
  const dir = mkdtempSync(join(tmpdir(), 'purust-miri-core-'));
  try {
    mkdirSync(join(dir, 'src/Effect'), { recursive: true });
    mkdirSync(join(dir, 'src/Data'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);
    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet, unsafeSet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
foreign import unsafeSet :: forall r1 r2 a. String -> a -> Record r1 -> Record r2
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
pub fn Record_Unsafe_unsafeSet(k: crate::UnknownType, v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_set_field(k.unwrap_string_ref(), v)
}
`);
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main, Mode(..), Tree(..), Tag(..)) where

import Effect (Effect)
import Data.Unit (Unit)
import Record.Unsafe as RU

foreign import addInt :: Int -> Int -> Int
foreign import mulInt :: Int -> Int -> Int
foreign import eqInt :: Int -> Int -> Boolean
foreign import divNum :: Number -> Number -> Number
foreign import negNum :: Number -> Number
foreign import isNaN :: Number -> Boolean
foreign import isNegZero :: Number -> Boolean
foreign import isPosInf :: Number -> Boolean
foreign import catStr :: String -> String -> String
foreign import eqStr :: String -> String -> Boolean
foreign import assertTrue :: String -> Boolean -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import runRuntimeAudit :: Effect Unit
foreign import printOk :: Effect Unit

data Mode = Fast | Safe | Strict
data Tree a = Leaf a | Branch (Tree a) a (Tree a)
newtype Tag = Tag Int

unTag :: Tag -> Int
unTag (Tag n) = n

mkTree :: Int -> Tree Int
mkTree n = if eqInt n 0 then Leaf 1 else Branch (mkTree (addInt n (-1))) n (mkTree (addInt n (-1)))

incTree :: Tree Int -> Tree Int
incTree (Leaf x) = Leaf (addInt x 1)
incTree (Branch l v r) = Branch (incTree l) (addInt v 1) (incTree r)

sumTree :: Tree Int -> Int
sumTree (Leaf x) = x
sumTree (Branch l v r) = addInt (sumTree l) (addInt v (sumTree r))

mapTree :: forall a b. (a -> b) -> Tree a -> Tree b
mapTree f (Leaf x) = Leaf (f x)
mapTree f (Branch l v r) = Branch (mapTree f l) (f v) (mapTree f r)

getLabel :: forall r. { label :: String | r } -> String
getLabel r = r.label

setCount :: forall r. Int -> { count :: Int | r } -> { count :: Int | r }
setCount n r = r { count = n }

main :: Effect Unit
main =
  let tUnique = incTree (mkTree 3)
      tBase = mkTree 3
      tShared = incTree tBase
      k = 5
      tMapped = mapTree (\\x -> addInt (mulInt x 2) k) tBase
      r1 = { count: 1, label: "r1_long_heap_label_exceeding_sso", mode: Fast, tag: Tag 7, ok: true, ratio: 1.5 }
      r1u = setCount 10 r1
      r1w = RU.unsafeSet "added" 99 r1u
      r2 = { count: 2, label: "r2", extra: "x" }
      r2u = setCount 20 r2
      lbl1 = getLabel r1
      lbl2 = getLabel r2
      added = RU.unsafeGet "added" r1w
      sCat = catStr "prefix_" "long_suffix_payload_exceeding_15_bytes"
      neg0 = negNum 0.0
      nanV = divNum 0.0 0.0
      infV = divNum 1.0 0.0
  in seqEff (assertTrue "unique tree" (eqInt (sumTree tUnique) 34))
    (seqEff (assertTrue "base tree" (eqInt (sumTree tBase) 19))
    (seqEff (assertTrue "shared tree" (eqInt (sumTree tShared) 34))
    (seqEff (assertTrue "mapped tree" (eqInt (sumTree tMapped) 113))
    (seqEff (assertTrue "rec count orig" (eqInt r1.count 1))
    (seqEff (assertTrue "rec count upd" (eqInt r1u.count 10))
    (seqEff (assertTrue "rec2 count upd" (eqInt r2u.count 20))
    (seqEff (assertTrue "rec tag" (eqInt (unTag r1.tag) 7))
    (seqEff (assertTrue "rec label1" (eqStr lbl1 "r1_long_heap_label_exceeding_sso"))
    (seqEff (assertTrue "rec label2" (eqStr lbl2 "r2"))
    (seqEff (assertTrue "rec widened" (eqInt added 99))
    (seqEff (assertTrue "str cat" (eqStr sCat "prefix_long_suffix_payload_exceeding_15_bytes"))
    (seqEff (assertTrue "ieee neg0" (isNegZero neg0))
    (seqEff (assertTrue "ieee nan" (isNaN nanV))
    (seqEff (assertTrue "ieee inf" (isPosInf infV))
    (seqEff runRuntimeAudit
    printOk)))))))))))))))
`);
    writeFileSync(join(dir, 'src/Main.rs'), `use std::sync::atomic::{AtomicUsize, Ordering};

pub fn Main_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Main_mulInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_mul(b as i32) as i64 }
pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_divNum(a: f64, b: f64) -> f64 { a / b }
pub fn Main_negNum(a: f64) -> f64 { -a }
pub fn Main_isNaN(x: f64) -> bool { x.is_nan() }
pub fn Main_isNegZero(x: f64) -> bool { x == 0.0 && x.is_sign_negative() }
pub fn Main_isPosInf(x: f64) -> bool { x.is_infinite() && x.is_sign_positive() }
pub fn Main_catStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    a.append_str(b.as_str())
}
pub fn Main_eqStr(a: crate::PursString, b: crate::PursString) -> bool { a == b }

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
        println!("MIRI_CORE_OK");
        purust_core::Value::Unit
    })))
}

pub fn Main_runRuntimeAudit() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|_| {
        // 1. Compact FuncNRepr layout, Static/Shared/Adapted/Deref/try_unwrap_orig/Drop
        assert_eq!(std::mem::size_of::<purust_core::Func1<purust_core::Value, purust_core::Value>>(), 16);
        assert_eq!(std::mem::size_of::<purust_core::Func2<purust_core::Value, purust_core::Value, purust_core::Value>>(), 16);
        assert_eq!(std::mem::size_of::<purust_core::PursString>(), 16);
        assert_eq!(std::mem::size_of::<purust_core::Value>(), 24);

        fn add_one(x: i64) -> i64 { x + 1 }
        let f_static = purust_core::Func1::<i64, i64>::Static(add_one);
        assert_eq!(f_static.invoke(41), 42);
        assert_eq!((*f_static)(41), 42);
        assert!(f_static.ptr_eq(&f_static.clone()));

        static DROPS: AtomicUsize = AtomicUsize::new(0);
        #[derive(Clone)]
        struct DropGuard;
        impl Drop for DropGuard { fn drop(&mut self) { DROPS.fetch_add(1, Ordering::Relaxed); } }

        let before = DROPS.load(Ordering::Relaxed);
        {
            let shared: purust_core::Func1<i64, i64> = purust_core::Func1::Shared(std::rc::Rc::new(|x| x * 2));
            let s2 = shared.clone();
            assert_eq!(shared.invoke(21), 42);
            assert_eq!((*s2)(21), 42);
            assert!(shared.ptr_eq(&s2));
            assert!(shared.try_unwrap_orig::<i64>().is_none());

            let adapted = purust_core::Func1::<purust_core::Value, purust_core::Value>::adapted(
                (shared.clone(), DropGuard),
                move |v| purust_core::Value::Int(s2.invoke(v.unwrap_int())),
            );
            let a2 = adapted.clone();
            assert_eq!(adapted.invoke(purust_core::Value::Int(21)).unwrap_int(), 42);
            assert_eq!((*a2)(purust_core::Value::Int(21)).unwrap_int(), 42);
            let (orig, _g): (purust_core::Func1<i64, i64>, DropGuard) = adapted.try_unwrap_orig().unwrap();
            assert_eq!(orig.invoke(21), 42);
            assert!(adapted.try_unwrap_orig::<String>().is_none());
        }
        assert!(DROPS.load(Ordering::Relaxed) >= before + 2);

        // 2. PursStringRepr strict provenance across inline, static, shared slice, COW append, UTF-16, non-ASCII
        let s_inline = purust_core::PursString::from_static_inline_ascii("hello");
        let s_static = purust_core::PursString::from_static_ref_ascii("static_long_string_payload_for_miri_strict_provenance");
        let s_static_sl = s_static.slice_bytes(7, 30);
        assert_eq!(s_static_sl.as_str(), "long_string_payload_for");
        let s_static_drop = s_static.clone().drop_cu(7).take_cu(11);
        assert_eq!(s_static_drop.as_str(), "long_string");

        let s_heap = purust_core::PursString::from_std_string("heap_string_with_more_than_15_bytes_for_cow".to_owned());
        let s_heap_alias = s_heap.clone();
        let s_slice = s_heap.slice_cu(5, 25);
        assert_eq!(s_slice.as_str(), "string_with_more_tha");
        let s_cow_shared = s_heap.append_str("_shared_tail");
        assert!(s_cow_shared.as_str().ends_with("_shared_tail"));
        assert_eq!(s_heap_alias.as_str(), "heap_string_with_more_than_15_bytes_for_cow");
        drop(s_heap_alias);
        let s_cow_uniq = purust_core::PursString::from_std_string("unique_heap_buffer_123456".to_owned())
            .append_str("_in_place")
            .with_append(|buf| buf.push_str("_more"));
        assert_eq!(s_cow_uniq.as_str(), "unique_heap_buffer_123456_in_place_more");
        assert_eq!(s_cow_uniq.into_std_string(), "unique_heap_buffer_123456_in_place_more");

        let s_u16 = purust_core::PursString::from_utf16(&[0x63, 0x61, 0x66, 0x00e9, 0xD83D, 0xDE80]);
        assert_eq!(s_u16.cu_len(), 6);
        assert_eq!(s_u16.cp_len(), 5);
        assert!(s_inline < purust_core::PursString::from_static_inline_ascii("hellp"));
        assert_eq!(purust_core::cmp_str_fast("abcdefgh1", "abcdefgh2"), std::cmp::Ordering::Less);

        // 3. StackStr, SmallStr, InlineStrArray (inline + heap spill)
        let mut st = purust_core::StackStr::<16>::new();
        st.push_str("abc");
        st.push('!');
        assert_eq!(st.as_str(), "abc!");
        st.push_str("_exceed_inline_capacity_trigger_heap_spill");
        assert_eq!(st.into_purs_string().as_str(), "abc!_exceed_inline_capacity_trigger_heap_spill");

        let sm1 = purust_core::SmallStr::from_str("short");
        let sm2 = purust_core::SmallStr::from_str("exceeds_22_byte_inline_smallstr_capacity");
        assert_eq!(sm1.clone().into_string(), "short");
        assert_eq!(sm2.clone().into_string(), "exceeds_22_byte_inline_smallstr_capacity");

        let mut isa = purust_core::InlineStrArray::new();
        for i in 0..10 {
            isa.push_str(&format!("entry_{i}_long_enough_to_spill"));
        }
        assert_eq!(isa.len(), 10);
        assert_eq!(isa.get_str(9), Some("entry_9_long_enough_to_spill"));

        // 4. PhaseArena task_scope + LazyCell + panic unwind recovery
        {
            let _task = perceus_ptr::PhaseArena::task_scope();
            let node = perceus_ptr::PerceusPtr::new_arena(String::from("arena_payload"));
            assert_eq!(node.as_str(), "arena_payload");
            let lazy = perceus_ptr::LazyCell::new(|| String::from("memoized_outside_arena"));
            assert_eq!(lazy.force(|f| f()).as_str(), "memoized_outside_arena");
            assert_eq!(lazy.force(|f| f()).as_str(), "memoized_outside_arena");
        }
        let unwind = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _task = perceus_ptr::PhaseArena::task_scope();
            let _live = perceus_ptr::PerceusPtr::new_arena(String::from("dropped_on_unwind"));
            panic!("expected_task_unwind");
        }));
        assert!(unwind.is_err());

        // 5. fast_exn CatchGuard / PureBoundaryGuard / pending payload + church_dispatch fast/overflow/unwind
        {
            assert!(!purust_core::fast_exn::is_active());
            let _cg = purust_core::fast_exn::CatchGuard::enter();
            assert!(purust_core::fast_exn::is_active());
            {
                let _pg = purust_core::fast_exn::PureBoundaryGuard::enter();
                assert!(!purust_core::fast_exn::is_active());
            }
            assert!(purust_core::fast_exn::is_active());
            purust_core::fast_exn::set_pending(std::sync::Arc::new(String::from("fast_exn_boom")));
            assert!(purust_core::fast_exn::has_pending());
            let got = purust_core::fast_exn::take_pending().unwrap();
            assert_eq!(got.downcast_ref::<String>().map(String::as_str), Some("fast_exn_boom"));
            assert!(!purust_core::fast_exn::has_pending());
        }
        assert!(!purust_core::fast_exn::is_active());
        {
            // Fast single-slot path
            let f1 = purust_core::Func1::<purust_core::Value, purust_core::Value>::Shared(std::rc::Rc::new(|v| {
                purust_core::church_dispatch::push(7, v)
            }));
            let (tag, payload) = purust_core::church_dispatch::dispatch(&f1, purust_core::mk_shared_string("church_fast_heap_string".to_owned()));
            assert_eq!(tag, 7);
            assert_eq!(payload.unwrap_string_ref(), "church_fast_heap_string");
            // Nested / overflow path + drop on unwind
            let g_outer = purust_core::church_dispatch::Guard::enter();
            let _t1 = purust_core::church_dispatch::push(1, purust_core::mk_shared_string("overflow_a_heap_string".to_owned()));
            let t2 = purust_core::church_dispatch::push(2, purust_core::mk_shared_string("overflow_b_heap_string".to_owned()));
            let (tag2, pay2) = purust_core::church_dispatch::take(g_outer, t2);
            assert_eq!(tag2, 2);
            assert_eq!(pay2.unwrap_string_ref(), "overflow_b_heap_string");
        }

        // 6. purust_par parallel map, join, join3, join4, join_rec, fold
        let data: Vec<i64> = (0..32).collect();
        let mapped = purust_core::purust_par::par_map_slice(&data, 4, |&x| x * 3 + 1);
        assert_eq!(mapped.len(), 32);
        assert_eq!(mapped[31], 94);
        let (ja, jb) = purust_core::purust_par::par_join(|| 10i64, || 32i64);
        assert_eq!(ja + jb, 42);
        let (j3a, j3b, j3c) = purust_core::purust_par::par_join3(|| 1i64, || 2i64, || 3i64);
        assert_eq!(j3a + j3b + j3c, 6);
        let (j4a, j4b, j4c, j4d) = purust_core::purust_par::par_join4(|| 1i64, || 2i64, || 3i64, || 4i64);
        assert_eq!(j4a + j4b + j4c + j4d, 10);
        fn fib_par(n: i64, d: u32) -> i64 {
            if n <= 1 { return n; }
            if d == 0 { return fib_par(n - 1, 0) + fib_par(n - 2, 0); }
            let (a, b) = purust_core::purust_par::par_join_rec(d, || fib_par(n - 1, d - 1), || fib_par(n - 2, d - 1));
            a + b
        }
        assert_eq!(fib_par(8, 2), 21);
        let folded = purust_core::purust_par::par_foldl_i32_slice(&data, 0i32, 4, |_i, &x| x as i32, |a, b| a.wrapping_add(b));
        assert_eq!(folded, 496);

        purust_core::Value::Unit
    })))
}
`);

    for (const threaded of [false, true]) {
      const modeName = threaded ? 'arc' : 'rc';
      const outDir = join(dir, `out-${modeName}`);
      console.log(`[miri] generating self-contained core workspace (${modeName})`);
      compileWithPurust(dir, outDir, ['src/**/*.purs'], threaded);
      const ws = join(outDir, 'purust_output');
      for (const m of MIRI_MODES) {
        console.log(`[miri] core (${modeName}) - ${m.label}`);
        const res = runChecked('cargo', [...MIRI_PREFIX, 'run'], {
          cwd: ws,
          env: {
            ...process.env,
            CARGO_BUILD_JOBS: CARGO_JOBS,
            MIRIFLAGS: m.flags,
            PURUST_THREADS: '2',
          },
          timeout: 300000,
        });
        assert.match(res.stdout, /MIRI_CORE_OK/, `expected MIRI_CORE_OK in ${modeName} (${m.label})`);
      }
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

function collectLibrarySourceGlobs() {
  const purustPkgs = [
    'prelude', 'effect', 'console', 'arrays', 'st', 'lazy', 'exceptions',
    'foldable-traversable', 'functions', 'integers', 'numbers', 'partial',
    'record', 'refs', 'strings', 'unfoldable', 'unsafe-coerce', 'enums',
    'ordered-collections',
  ];
  const purePkgs = [
    'bifunctors', 'const', 'contravariant', 'control', 'distributive', 'either',
    'functors', 'identity', 'invariant', 'maybe', 'newtype', 'nonempty', 'orders',
    'profunctor', 'safe-coerce', 'tailrec', 'tuples',
    'type-equality', 'typelevel-prelude', 'lists',
  ];
  const spagoP = join(ROOT, '.spago/p');
  if (!existsSync(spagoP)) return null;
  const globs = ['src/**/*.purs'];
  for (const pkg of purustPkgs) {
    const pkgDir = join(WORKSPACE_ROOT, `purust-${pkg}`);
    if (!existsSync(join(pkgDir, 'src'))) return null;
    globs.push(join(pkgDir, 'src/**/*.purs'));
  }
  const spagoEntries = readdirSync(spagoP);
  for (const pkg of purePkgs) {
    const hit = spagoEntries.find((e) => e.startsWith(`${pkg}-`));
    if (!hit) return null;
    globs.push(join(spagoP, hit, 'src/**/*.purs'));
  }
  return globs;
}

function runLibraryFfiSuite() {
  if (SKIP_LIBS) {
    console.log('[miri] skipping purust-* library FFI suite (--skip-libs)');
    return;
  }
  const sourceGlobs = collectLibrarySourceGlobs();
  if (!sourceGlobs) {
    if (REQUIRE_LIBS) {
      throw new Error('Sibling purust-* libraries or .spago/p registry sources not found (--require-libs)');
    }
    console.log('[miri] skipping purust-* library FFI suite (sibling ports or .spago/p not present)');
    return;
  }
  const dir = mkdtempSync(join(tmpdir(), 'purust-miri-libs-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main, Mode(..), BoxedVal(..), WrapInt(..), Tree(..)) where

import Prelude
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STA
import Data.Either (Either(..))
import Data.Lazy as Lazy
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String as Str
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception as Exn
import Record.Builder as RB
import Record.Unsafe as RU
import Type.Proxy (Proxy(..))

data Mode = Fast | Safe | Strict | Debug
derive instance eqMode :: Eq Mode
instance showMode :: Show Mode where
  show Fast = "Fast"
  show Safe = "Safe"
  show Strict = "Strict"
  show Debug = "Debug"

newtype WrapInt = WrapInt Int
derive instance eqWrapInt :: Eq WrapInt
instance showWrapInt :: Show WrapInt where
  show (WrapInt n) = "W(" <> show n <> ")"

data BoxedVal
  = BEmpty
  | BNode Int String Number Boolean Mode WrapInt

instance showBoxedVal :: Show BoxedVal where
  show BEmpty = "BEmpty"
  show (BNode i s n b m w) = "BNode(" <> show i <> "," <> s <> "," <> show n <> "," <> show b <> "," <> show m <> "," <> show w <> ")"

data Tree = Leaf Int | Branch Tree Int Tree

mkTree :: Int -> Tree
mkTree 0 = Leaf 1
mkTree n = Branch (mkTree (n - 1)) n (mkTree (n - 1))

incTree :: Tree -> Tree
incTree (Leaf x) = Leaf (x + 1)
incTree (Branch l v r) = Branch (incTree l) (v + 1) (incTree r)

sumTree :: Tree -> Int
sumTree (Leaf x) = x
sumTree (Branch l v r) = sumTree l + v + sumTree r

testSTArrays :: String
testSTArrays = ST.run do
  aInt <- STA.new
  _ <- STA.push 10 aInt
  _ <- STA.push 20 aInt
  _ <- STA.push 30 aInt
  _ <- STA.poke 1 25 aInt
  _ <- STA.modify 2 (_ + 5) aInt
  aClone <- STA.clone aInt
  _ <- STA.poke 0 999 aClone
  f1 <- STA.freeze aInt
  fClone <- STA.unsafeFreeze aClone
  _ <- STA.push 99 aInt
  u1 <- STA.unsafeFreeze aInt
  t1 <- STA.unsafeThaw u1
  _ <- STA.poke 0 777 t1
  u2 <- STA.unsafeFreeze t1

  aNum <- STA.new
  _ <- STA.push (-0.0) aNum
  _ <- STA.push Number.nan aNum
  _ <- STA.push Number.infinity aNum
  _ <- STA.push (-Number.infinity) aNum
  fNum <- STA.unsafeFreeze aNum

  aBox <- STA.new
  _ <- STA.push (BNode 1 "short" 1.5 true Fast (WrapInt 7)) aBox
  _ <- STA.push (BNode 2 "long_heap_backed_string_exceeding_15_bytes" (-0.0) false Strict (WrapInt 9)) aBox
  _ <- STA.push BEmpty aBox
  p0 <- STA.peek 1 aBox
  fBox <- STA.freeze aBox
  _ <- STA.poke 0 BEmpty aBox
  fBox2 <- STA.unsafeFreeze aBox

  rInt <- STRef.new 1
  _ <- STRef.modify (_ + 41) rInt
  vInt <- STRef.read rInt
  rStr <- STRef.new "init"
  _ <- STRef.write "updated_long_heap_string_for_stref" rStr
  vStr <- STRef.read rStr

  pure $
    "f1=" <> show f1
      <> " fc=" <> show fClone
      <> " u1=" <> show u1
      <> " u2=" <> show u2
      <> " numLen=" <> show (Array.length fNum)
      <> " peek1=" <> show p0
      <> " box0=" <> show (Array.index fBox 0)
      <> " box2_0=" <> show (Array.index fBox2 0)
      <> " ref=" <> show vInt <> ":" <> vStr

getLabel :: forall r. { label :: String | r } -> String
getLabel r = r.label

setCount :: forall r. Int -> { count :: Int | r } -> { count :: Int | r }
setCount n r = r { count = n }

testRecords :: String
testRecords =
  let
    r1 = { count: 1, label: "r1_long_string_heap_payload", mode: Fast, wrap: WrapInt 3, flag: true, ratio: 2.5 }
    r2 = { count: 2, label: "r2", extra: "extra_val" }
    r1u = setCount 10 r1
    r2u = setCount 20 r2
    r1w :: { added :: Int, count :: Int, label :: String, mode :: Mode, wrap :: WrapInt, flag :: Boolean, ratio :: Number }
    r1w = RU.unsafeSet "added" 999 r1u
    built = RB.build (RB.insert (Proxy :: Proxy "k") "built_heap_value_longer_than_15" >>> RB.modify (Proxy :: Proxy "count") (_ + 5)) { count: 100 }
  in
    getLabel r1 <> "|" <> getLabel r2 <> "|" <> show r1.count <> "|" <> show r1u.count <> "|" <> show r2u.count <> "|" <> show r1w.added <> "|" <> built.k <> ":" <> show built.count

testStrings :: String
testStrings =
  let
    sShort = "hello"
    sStatic = "this_is_a_static_string_longer_than_fifteen_bytes_abcdef"
    sStaticDrop = CU.drop 5 sStatic
    sStaticTake = CU.take 24 sStaticDrop
    sDyn = sShort <> "_dynamic_" <> "concat_payload_to_force_heap_allocation_" <> show 42
    sShared = sDyn
    sSlice1 = CU.slice 6 30 sDyn
    sSlice2 = CU.drop 4 (CU.take 40 sShared)
    sCow = sDyn <> "_appended_tail_cow"
    sUni = "caf\\x00E9_\\x1F680_rocket_long_unicode_string_for_cu_cp_slicing"
    uCuLen = CU.length sUni
    uCpLen = CP.length sUni
    uDrop = CP.drop 5 sUni
    uTake = CP.take 12 uDrop
  in
    sStaticTake <> "|" <> sSlice1 <> "|" <> sSlice2 <> "|" <> show (CU.length sCow) <> "|" <> show uCuLen <> ":" <> show uCpLen <> ":" <> uTake <> "|" <> show (Str.length sUni)

testMaps :: String
testMaps =
  let
    mInt0 = Map.fromFoldable (map (\\i -> Tuple i (i * 10)) (Array.range 1 24))
    mInt1 = Map.insert 100 1000 (Map.delete 5 mInt0)
    mInt2 = Map.union mInt1 (Map.fromFoldable [ Tuple 5 555, Tuple 200 2000 ])
    strKeys = map (\\i -> Tuple ("key_" <> show i <> "_payload") (i * 3)) (Array.range 1 20)
    mStr0 = Map.fromFoldable strKeys
    mStr1 = Map.insert "short" 77 (Map.insert "a_very_long_string_key_for_avl_and_cow" 88 (Map.delete "key_3_payload" mStr0))
    mStr2 = map (_ + 10) (Map.filter (_ > 10) mStr1)
  in
    show (Map.size mInt0) <> ":" <> show (Map.lookup 5 mInt1) <> ":" <> show (Map.lookup 5 mInt2)
      <> "|" <> show (Map.size mStr0) <> ":" <> show (Map.lookup "short" mStr1) <> ":" <> show (Map.lookup "a_very_long_string_key_for_avl_and_cow" mStr2)

testLazy :: String
testLazy =
  let
    lz1 = Lazy.defer \\_ -> "lazy_computed_heap_string_" <> show (Array.foldl (+) 0 (Array.range 1 10))
    lz2 = Lazy.defer \\_ -> BNode 5 "from_lazy" 3.25 true Debug (WrapInt 55)
  in
    Lazy.force lz1 <> "|" <> Lazy.force lz1 <> "|" <> show (Lazy.force lz2)

testExceptions :: Effect String
testExceptions = do
  r1 <- Exn.try do
    let _live = "heap_allocated_string_across_unwind_boundary"
    let _arr = Array.range 1 16
    Exn.throwException (Exn.error ("boom:" <> _live <> ":" <> show (Array.length _arr)))
  r2 <- Exn.try do
    inner <- Exn.try do
      Exn.throwException (Exn.error "inner_boom")
    case inner of
      Left e -> pure ("caught_inner:" <> Exn.message e)
      Right _ -> pure "unexpected"
  let s1 = case r1 of
        Left e -> "err1=" <> Exn.message e
        Right _ -> "unexpected1"
  let s2 = case r2 of
        Left e -> "unexpected2=" <> Exn.message e
        Right v -> "ok2=" <> v
  pure (s1 <> "|" <> s2)

testArraysAndTrees :: String
testArraysAndTrees =
  let
    xs = Array.range 1 24
    ys = map (\\x -> x * 3 + 1) xs
    zs = Array.filter (\\x -> x > 20) ys
    sorted = Array.sort [ 9, 1, 5, 3, 8, 2, 7, 4, 6, 0 ]
    zipped = Array.zipWith (+) sorted (Array.reverse sorted)
    tUnique = incTree (mkTree 4)
    tBase = mkTree 4
    tShared = incTree tBase
  in
    "sum=" <> show (Array.foldl (+) 0 zs)
      <> "|zip=" <> show (Array.foldl (+) 0 zipped)
      <> "|tU=" <> show (sumTree tUnique)
      <> "|tB=" <> show (sumTree tBase)
      <> "|tS=" <> show (sumTree tShared)

main :: Effect Unit
main = do
  exnRes <- testExceptions
  log (testSTArrays <> "\\n" <> testRecords <> "\\n" <> testStrings <> "\\n" <> testMaps <> "\\n" <> testLazy <> "\\n" <> exnRes <> "\\n" <> testArraysAndTrees <> "\\nMIRI_LIBS_OK")
`);

    for (const threaded of [false, true]) {
      const modeName = threaded ? 'arc' : 'rc';
      const outDir = join(dir, `out-${modeName}`);
      console.log(`[miri] generating purust-* library FFI workspace (${modeName})`);
      compileWithPurust(dir, outDir, sourceGlobs, threaded);
      const ws = join(outDir, 'purust_output');
      for (const m of MIRI_MODES) {
        console.log(`[miri] libs (${modeName}) - ${m.label}`);
        const res = runChecked('cargo', [...MIRI_PREFIX, 'run'], {
          cwd: ws,
          env: {
            ...process.env,
            CARGO_BUILD_JOBS: CARGO_JOBS,
            MIRIFLAGS: m.flags,
            PURUST_THREADS: '2',
          },
          timeout: 300000,
        });
        assert.match(res.stdout, /MIRI_LIBS_OK/, `expected MIRI_LIBS_OK in ${modeName} (${m.label})`);
        assert.match(res.stdout, /f1=\[10,25,35\] fc=\[999,25,35\] u1=\[10,25,35,99\] u2=\[777,25,35,99\]/);
        assert.match(res.stdout, /24:Nothing:\(Just 555\)\|20:\(Just 77\):\(Just 98\)/);
        assert.match(res.stdout, /sum=855\|zip=90\|tU=73\|tB=42\|tS=73/);
      }
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

checkMiriInstalled();
runPerceusPtrSuite();
runGeneratedCoreSuite();
runLibraryFfiSuite();
console.log('[miri] ALL SUITES PASSED');
