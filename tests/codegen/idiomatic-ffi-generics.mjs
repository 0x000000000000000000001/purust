// Multi-type Rc and threaded Arc tests for generic idiomatic Rust FFI:
// generic opaque handle structs (`pub struct Store<V>`), generic `Rc<T>` / `&Rc<T>`
// with automatic `__pborrow` and zero-alloc `Rc<dyn Any>` downcasting,
// `Unit -> a` -> `impl Fn() -> A`, `a -> Effect b` -> `impl Fn(A) -> B`,
// and generic handle parameters inside callbacks.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { adaptFfi } from '../../output/Purust.IdiomaticFfi/index.js';
import { codegenPreludeWithRenamesAndLayouts } from '../../output/Purust.CodeGen/index.js';
import { empty as emptyMap, fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { empty as emptySet } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Array as ArrTy, Boolean as BoolTy, Char as CharTy, ForAll, Func, Int, String as Str, TypeVar, Unit as UnitTy,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import { threadedPrelude, threadedRust } from '../../src/Purust/Threading.js';

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));
const mkForeigns = (entries) =>
  mapFromFoldable(ordString)(foldableArray)(entries.map(([k, ty]) => new Tuple(k, new Just(ty))));

const effTy = (inner) => new ADT('Effect', ['Effect', 'Effect'], [inner]);
const maybeTy = (inner) => new ADT('Maybe', ['Data', 'Maybe', 'Maybe'], [inner]);
const nodeTy = new ADT('Node', ['Demo', 'Node'], []);
const boxMapTy = (a) => new ADT('BoxMap', ['Demo', 'BoxMap'], [a]);
const scopeHandleTy = (a) => new ADT('Scope', ['Demo', 'Scope'], [a]);
const textBufTy = new ADT('TextBuf', ['Demo', 'TextBuf'], []);
const tvA = new TypeVar('a');
const tvB = new TypeVar('b');
const tvR = new TypeVar('r');

const rustSource = `
use std::any::Any;
use std::collections::HashMap;
use std::ops::Deref;
use std::rc::Rc;
use std::sync::Mutex;

pub struct BoxMap<V>(Mutex<HashMap<String, V>>);

pub fn newBoxMap<V>() -> BoxMap<V> {
    BoxMap(Mutex::new(HashMap::new()))
}

pub fn putBox<V: Clone>(m: &BoxMap<V>, k: String, v: V) -> V {
    let mut g = m.0.lock().unwrap();
    g.entry(k).or_insert(v).clone()
}

pub fn getBox<V: Clone>(m: &BoxMap<V>, k: &str) -> Option<V> {
    m.0.lock().unwrap().get(k).cloned()
}

pub fn sameRef<T>(a: &Rc<T>, b: &Rc<T>) -> bool {
    Rc::ptr_eq(a, b)
}

pub fn roundtripAny<T: Any + 'static>(x: Rc<T>, eq: impl Fn(&Rc<T>, &Rc<T>) -> bool, f: impl Fn(Rc<T>) -> Rc<T>) -> Rc<T> {
    let erased: Rc<dyn Any + 'static> = x.clone();
    let back: Rc<T> = erased.downcast::<T>().expect("zero-alloc downcast");
    assert!(Rc::ptr_eq(&x, &back));
    assert!(eq(&x, &back));
    f(back)
}

pub fn withThunk<A>(body: impl Fn() -> A) -> A {
    body()
}

pub fn mapEff<A, B>(f: impl Fn(A) -> B, xs: Vec<A>) -> Vec<B> {
    xs.into_iter().map(f).collect()
}

pub struct Scope<A>(A);

pub fn withScope<A: Clone, R>(seed: A, body: impl Fn(Scope<A>) -> R) -> R {
    body(Scope(seed))
}

pub fn readScope<A: Clone>(s: &Scope<A>) -> A {
    s.0.clone()
}

pub enum TextBuf {
    Utf8(Box<dyn Any + 'static>, *const u8, usize),
    Utf16(Vec<u16>),
}
unsafe impl Send for TextBuf {}
unsafe impl Sync for TextBuf {}

pub fn newTextBuf(src: Result<&str, Vec<u16>>) -> TextBuf {
    match src {
        Ok(s) => {
            let b = Box::new(s.to_owned());
            let (p, n) = (b.as_ptr(), b.len());
            TextBuf::Utf8(b, p, n)
        }
        Err(u) => TextBuf::Utf16(u),
    }
}

pub fn newSharedTextBuf<S: AsRef<str> + 'static>(src: Result<S, Vec<u16>>) -> TextBuf {
    match src {
        Ok(s) => {
            let b = Box::new(s);
            let sl: &str = (*b).as_ref();
            let (p, n) = (sl.as_ptr(), sl.len());
            TextBuf::Utf8(b, p, n)
        }
        Err(u) => TextBuf::Utf16(u),
    }
}

pub fn readTextBuf(b: &TextBuf) -> Result<&str, &[u16]> {
    match b {
        TextBuf::Utf8(_, p, n) => Ok(unsafe { std::str::from_utf8_unchecked(std::slice::from_raw_parts(*p, *n)) }),
        TextBuf::Utf16(u) => Err(u.as_slice()),
    }
}

pub fn sliceSharedBuf(b: &TextBuf, lo: usize, hi: usize) -> Result<(&dyn Any, std::ops::Range<usize>), &[u16]> {
    match b {
        TextBuf::Utf8(owner, _, _) => Ok((&**owner, lo..hi)),
        TextBuf::Utf16(u) => Err(&u[lo..hi]),
    }
}

pub fn echoUnit(u: u16) -> u16 {
    u
}

pub fn repeatEff<A>(n: i64, eff: impl Fn() -> A) -> Vec<A> {
    (0..n).map(|_| eff()).collect()
}

pub fn sameDeref<T: Deref>(a: &T, b: &T) -> bool {
    std::ptr::eq(&**a as *const _ as *const (), &**b as *const _ as *const ())
}

pub fn roundtripDeref<T: Deref + Clone + 'static>(
    x: T,
    eq: impl Fn(&T, &T) -> bool,
    f: impl Fn(T) -> T,
) -> T {
    let boxed: Rc<dyn Any + 'static> = Rc::new(x.clone());
    let back: &T = boxed.downcast_ref::<T>().expect("deref downcast");
    assert!(sameDeref(&x, back));
    assert!(eq(&x, back));
    f(back.clone())
}
`;

const foreigns = mkForeigns([
  ['newBoxMap', new ForAll('a', effTy(boxMapTy(tvA)))],
  ['putBox', new ForAll('a', new Func([boxMapTy(tvA), Str.value, tvA], effTy(tvA)))],
  ['getBox', new ForAll('a', new Func([boxMapTy(tvA), Str.value], effTy(maybeTy(tvA))))],
  ['sameRef', new Func([nodeTy, nodeTy], BoolTy.value)],
  ['roundtripAny', new Func([nodeTy, new Func([nodeTy, nodeTy], BoolTy.value), new Func([nodeTy], nodeTy)], nodeTy)],
  ['withThunk', new ForAll('a', new Func([new Func([UnitTy.value], tvA)], tvA))],
  ['mapEff', new ForAll('a', new ForAll('b', new Func([new Func([tvA], effTy(tvB)), new ArrTy(tvA)], effTy(new ArrTy(tvB)))))],
  ['withScope', new ForAll('a', new ForAll('r', new Func([tvA, new Func([scopeHandleTy(tvA)], effTy(tvR))], effTy(tvR))))],
  ['readScope', new ForAll('a', new Func([scopeHandleTy(tvA)], effTy(tvA)))],
  ['newTextBuf', new Func([Str.value], textBufTy)],
  ['newSharedTextBuf', new Func([Str.value], textBufTy)],
  ['readTextBuf', new Func([textBufTy], Str.value)],
  ['sliceSharedBuf', new Func([textBufTy, Int.value, Int.value], Str.value)],
  ['echoUnit', new Func([CharTy.value], CharTy.value)],
  ['repeatEff', new ForAll('a', new Func([Int.value, effTy(tvA)], effTy(new ArrTy(tvA))))],
  ['sameDeref', new Func([nodeTy, nodeTy], BoolTy.value)],
  ['roundtripDeref', new Func([nodeTy, new Func([nodeTy, nodeTy], BoolTy.value), new Func([nodeTy], nodeTy)], nodeTy)],
]);

function compileAndRun(threaded) {
  const cfg = {
    modName: 'Demo',
    modPrefix: 'Demo_',
    threaded,
    valueEnums: emptyMap,
    fieldRenames: emptyMap,
    knownRecordShapes: emptySet,
    foreignDataNames: ['BoxMap', 'Scope', 'TextBuf'],
  };
  const adapted = adaptFfi(cfg)(foreigns)(rustSource);
  assert.equal(adapted.isIdiomatic, true);
  assert.match(adapted.code, /pub type BoxMap = __purust_ffi::BoxMap<purust_core::Value>;/);
  assert.match(adapted.code, /pub type Scope = __purust_ffi::Scope<purust_core::Value>;/);
  assert.match(adapted.code, /pub fn Demo_sameRef__pborrow\(a0: &std::rc::Rc<crate::Node>, a1: &std::rc::Rc<crate::Node>\) -> bool/);
  assert.match(adapted.code, /__purust_ffi::newBoxMap::<purust_core::Value>\(\)/);
  assert.doesNotMatch(adapted.code, /use purust_core::/);

  const dir = mkdtempSync(join(tmpdir(), `purust-ffi-gen-${threaded ? 'arc' : 'rc'}-`));
  try {
    const perceusFlags = threaded ? ['--cfg', 'feature="threaded"'] : [];
    const rPerceus = spawnSync('rustc', ['--crate-name', 'perceus_ptr', '--crate-type', 'lib', '--edition=2021', ...perceusFlags, runtime, '-o', join(dir, 'libperceus_ptr.rlib')], { encoding: 'utf8' });
    assert.equal(rPerceus.status, 0, rPerceus.stderr);

    let prelude = codegenPreludeWithRenamesAndLayouts(emptyMap)(emptyMap)([]);
    if (threaded) prelude = threadedPrelude(prelude);
    writeFileSync(join(dir, 'purust_core.rs'), prelude);
    const rCore = spawnSync('rustc', ['--crate-name', 'purust_core', '--crate-type', 'lib', '--edition=2021', '--extern', `perceus_ptr=${join(dir, 'libperceus_ptr.rlib')}`, join(dir, 'purust_core.rs'), '-o', join(dir, 'libpurust_core.rlib')], { encoding: 'utf8' });
    assert.equal(rCore.status, 0, rCore.stderr);

    let mainRs = `
pub use purust_core::{Value, UnknownType, PursString, Func1, Func2, mk_int, mk_number, mk_array};
pub mod Purs_Data_Maybe {
    #[derive(Clone)]
    pub enum Maybe {
        Nothing,
        Just(purust_core::Value),
    }
    purust_core::purust_impl_adt!(Maybe);
    impl purust_core::PurustFreeze for Maybe {}
}
#[derive(Clone, Debug, PartialEq)]
pub enum Node {
    Leaf(i64, f64, PursString, bool),
}
${adapted.code}
fn main() {
    // 1. Generic opaque handle BoxMap<V> across Int, Number (-0.0, NaN, Inf), String, Bool, ADT
    let m = Demo_newBoxMap__eff().into_class_shared::<crate::BoxMap>();
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("i"), Value::Int(42));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("neg0"), Value::Number(-0.0));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("nan"), Value::Number(f64::NAN));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("inf"), Value::Number(f64::INFINITY));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("s"), Value::SharedString(PursString::from_str_slice("héllo")));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("b"), Value::Bool(true));
    let n1 = std::rc::Rc::new(Node::Leaf(7, -0.0, PursString::from_str_slice("node"), true));
    let n2 = std::rc::Rc::new(Node::Leaf(7, -0.0, PursString::from_str_slice("node"), true));
    let _ = Demo_putBox__eff(m.clone(), PursString::from_str_slice("adt"), Value::box_shared(n1.clone()));

    let get_just = |k: &str| -> Option<Value> {
        let mv = Demo_getBox__eff(m.clone(), PursString::from_str_slice(k)).into_class_shared::<Purs_Data_Maybe::Maybe>();
        match &*mv {
            Purs_Data_Maybe::Maybe::Just(v) => Some(v.clone()),
            Purs_Data_Maybe::Maybe::Nothing => None,
        }
    };
    assert_eq!(get_just("i").unwrap().unwrap_int(), 42);
    let neg0 = get_just("neg0").unwrap().unwrap_number();
    assert!(neg0 == 0.0 && neg0.is_sign_negative());
    assert!(get_just("nan").unwrap().unwrap_number().is_nan());
    assert!(get_just("inf").unwrap().unwrap_number().is_infinite());
    assert_eq!(get_just("s").unwrap().unwrap_purs_string().as_str(), "héllo");
    assert_eq!(get_just("b").unwrap().unwrap_bool(), true);
    assert!(get_just("missing").is_none());
    let adt_back = get_just("adt").unwrap().into_class_shared::<Node>();
    assert!(Demo_sameRef__pborrow(&n1, &adt_back));
    assert!(!Demo_sameRef__pborrow(&n1, &n2));

    // 2. Generic Rc<T> -> Rc<dyn Any> downcast + &Rc<T> callback + Rc<T> callback
    let eq_fn: Func2<std::rc::Rc<Node>, std::rc::Rc<Node>, bool> = Func2::Static(|a, b| *a == *b);
    let bump_fn: Func1<std::rc::Rc<Node>, std::rc::Rc<Node>> = Func1::Static(|a| {
        let Node::Leaf(i, f, s, b) = &*a;
        std::rc::Rc::new(Node::Leaf(i + 1, *f, s.clone(), !b))
    });
    let n3 = Demo_roundtripAny(n1.clone(), eq_fn.clone(), bump_fn.clone());
    assert!(matches!(&*n3, Node::Leaf(8, _, _, false)));

    // 3. Unit -> a bridged to impl Fn() -> A
    let th: Func1<(), Value> = Func1::Static(|()| Value::Int(99));
    assert_eq!(Demo_withThunk(th).unwrap_int(), 99);

    // 4. (a -> Effect b) -> Array a -> Effect (Array b)
    let eff_fn: Func1<Value, Value> = Func1::Static(|v| {
        Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| Value::Int(v.unwrap_int() * 3))))
    });
    let xs = mk_array(vec![Value::Int(2), Value::Int(5), Value::Int(10)]);
    let ys = Demo_mapEff__eff(eff_fn, xs).unwrap_array();
    let got: Vec<i64> = ys.iter().map(|v| v.unwrap_int()).collect();
    assert_eq!(got, vec![6, 15, 30]);

    // 5. Generic opaque handle passed into callback (withScope)
    let body_fn: Func1<std::rc::Rc<crate::Scope>, Value> = Func1::Static(|sc| {
        Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| Demo_readScope__eff(sc.clone()))))
    });
    let out = Demo_withScope__eff(Value::SharedString(PursString::from_str_slice("scoped")), body_fn);
    assert_eq!(out.unwrap_purs_string().as_str(), "scoped");

    // 6. Lossless UTF-16 String <-> Result<&str, Vec<u16>> / Result<&str, &[u16]> and Char <-> u16
    let b_ascii = Demo_newTextBuf__pborrow(&PursString::from_str_slice("hello"));
    assert_eq!(Demo_readTextBuf__pborrow(&b_ascii).as_str(), "hello");
    let b_bmp = Demo_newTextBuf__pborrow(&PursString::from_utf8_slice("© — café"));
    assert_eq!(Demo_readTextBuf__pborrow(&b_bmp).as_str(), "© — café");
    let lone = PursString::from_utf16(&[0x0041, 0xD83E, 0x0042]);
    let b_lone = Demo_newTextBuf__pborrow(&lone);
    assert_eq!(purust_core::purust_string_to_utf16(Demo_readTextBuf__pborrow(&b_lone).as_str()), vec![0x0041, 0xD83E, 0x0042]);
    // 6b. Zero-copy shared String <-> Result<S, Vec<u16>> and sub-slice Result<(&dyn Any, Range<usize>), &[u16]>
    let long_s = PursString::from_std_string("zero_copy_shared_typescript_source_file_content".into());
    let b_shared = Demo_newSharedTextBuf(long_s.clone());
    assert_eq!(Demo_readTextBuf__pborrow(&b_shared).as_str(), long_s.as_str());
    let sub_s = Demo_sliceSharedBuf__pborrow(&b_shared, 10, 34);
    assert_eq!(sub_s.as_str(), "shared_typescript_source");
    let b_shared_lone = Demo_newSharedTextBuf(lone.clone());
    assert_eq!(purust_core::purust_string_to_utf16(Demo_readTextBuf__pborrow(&b_shared_lone).as_str()), vec![0x0041, 0xD83E, 0x0042]);
    let sur_ch = purust_core::purust_char_from_code_unit(0xD83E);
    assert_eq!(Demo_echoUnit(sur_ch), sur_ch);

    // 7. Multi-call Effect a callback (Fn, not just FnOnce)
    let counter = std::sync::Arc::new(std::sync::atomic::AtomicI64::new(10));
    let c2 = counter.clone();
    let eff_tick = Value::Func1(Func1::Shared(std::rc::Rc::new(move |_| {
        Value::Int(c2.fetch_add(1, std::sync::atomic::Ordering::SeqCst))
    })));
    let ticks = Demo_repeatEff__eff(3, eff_tick).unwrap_array();
    let tick_vals: Vec<i64> = ticks.iter().map(|v| v.unwrap_int()).collect();
    assert_eq!(tick_vals, vec![10, 11, 12]);

    // 8. Generic Deref + Clone + 'static passthrough (works on Rc, Arc, and PerceusPtr!)
    assert!(Demo_sameDeref__pborrow(&n1, &adt_back));
    assert!(!Demo_sameDeref__pborrow(&n1, &n2));
    let n4 = Demo_roundtripDeref(n1.clone(), eq_fn, bump_fn);
    assert!(matches!(&*n4, Node::Leaf(8, _, _, false)));

    println!("OK");
}
`;
    if (threaded) mainRs = threadedRust(mainRs);
    writeFileSync(join(dir, 'main.rs'), mainRs);
    const rBin = spawnSync('rustc', ['--edition=2021', '-L', dir, '--extern', `purust_core=${join(dir, 'libpurust_core.rlib')}`, '--extern', `perceus_ptr=${join(dir, 'libperceus_ptr.rlib')}`, join(dir, 'main.rs'), '-o', join(dir, 'bin')], { encoding: 'utf8' });
    assert.equal(rBin.status, 0, `${rBin.stderr}\n---\n${mainRs}`);

    const rRun = spawnSync(join(dir, 'bin'), [], { encoding: 'utf8' });
    assert.equal(rRun.status, 0, rRun.stderr);
    assert.equal(rRun.stdout.trim(), 'OK');
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('generic idiomatic FFI handles, Rc<T> ptr_eq/downcast, and callbacks (Rc mode)', () => {
  compileAndRun(false);
});

test('generic idiomatic FFI handles, Arc<T> ptr_eq/downcast, and callbacks (threaded Arc mode)', () => {
  compileAndRun(true);
});
