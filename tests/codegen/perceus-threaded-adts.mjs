// Regression tests for PerceusLowering, threadedModuleRust PerceusPtr lowering,
// immortal nullary singletons and CAFs, mixed Arc-pinned FFI interop, and
// PurustFreeze cross-thread immutability across Int, Number, String, Boolean,
// Record, ADT, and Map values.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { fromFoldable as mapFromFoldable } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable, member as setMember } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  computePerceusPlan,
  extractModulePerceusInfo,
} from '../../output/Purust.PerceusLowering/index.js';
import {
  threadedModuleRust,
  threadedPrelude,
} from '../../output/Purust.Threading/index.js';

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

test('PerceusLowering upgrades safe ADTs, keeps Arc-pinned FFI ADTs, and propagates purity', () => {
  const modTypesSrc = `
pub enum Tree { Leaf, Node(i64, std::rc::Rc<Tree>, std::rc::Rc<Tree>) }
purust_core::purust_impl_adt!(Tree);
pub enum TransTree { TLeaf }
purust_core::purust_impl_adt!(TransTree);
pub enum LegacyBox { Boxed(i64) }
purust_core::purust_impl_adt!(LegacyBox);
`;
  const modPureFfiSrc = `
pub enum PureWrap { Wrap(std::rc::Rc<Purs_Demo_Types::Tree>) }
purust_core::purust_impl_adt!(PureWrap);
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
use Purs_Demo_Types::Tree;
pub fn make_leaf() -> Rc<Tree> { Rc::new(Tree::Leaf) }
// __PURUST_FFI_END__
`;
  const modArcFfiSrc = `
// __PURUST_FFI_BEGIN__
use std::sync::Arc;
use Purs_Demo_Types::LegacyBox;
pub fn inspect(x: std::rc::Rc<LegacyBox>) -> i64 {
    let _a: Arc<i64> = Arc::new(1);
    match &*x { LegacyBox::Boxed(v) => *v }
}
// __PURUST_FFI_END__
`;
  const modTransitiveFfiSrc = `
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
use Purs_Demo_Types::{TransTree, LegacyBox};
pub fn mix(_t: Rc<TransTree>, _b: Rc<LegacyBox>) -> i64 { 0 }
// __PURUST_FFI_END__
`;
  const modOpaqueFfiSrc = `
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
pub struct OpaqueHandle(pub i64);
pub fn mk_handle() -> Rc<OpaqueHandle> { Rc::new(OpaqueHandle(7)) }
// __PURUST_FFI_END__
`;
  const modControlLazySrc = `
pub struct Lazy { pub defer: purust_core::Func1<purust_core::Value, purust_core::Value> }
purust_core::purust_impl_adt!(Lazy);
`;
  const modDataLazySrc = `
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
pub struct Lazy(pub i64);
pub fn force(x: Rc<Lazy>) -> i64 { x.0 }
// __PURUST_FFI_END__
`;
  const modCoreAstSrc = `
pub enum ExprType { TyInt }
purust_core::purust_impl_adt!(ExprType);
pub enum CaseGuard { Guarded(i64) }
purust_core::purust_impl_adt!(CaseGuard);
`;
  const modMuTySrc = `
pub enum Ty { TyVar(i64) }
purust_core::purust_impl_adt!(Ty);
`;
  const modMultiUseSrc = `
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
use Purs_Core_Ast::{
    ExprType as Ty,
    CaseGuard,
};
pub fn decode(v: Value) -> Rc<Ty> {
    let _c = Value::Class(Rc::new(1_i64));
    let g = CaseGuard::Guarded(1);
    let _gr = Rc::new(g);
    v.unwrap_class_shared::<Ty>()
}
// __PURUST_FFI_END__
`;

  const infos = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Demo_Types', extractModulePerceusInfo('Demo_Types')(modTypesSrc)),
    new Tuple('Demo_PureFfi', extractModulePerceusInfo('Demo_PureFfi')(modPureFfiSrc)),
    new Tuple('Demo_ArcFfi', extractModulePerceusInfo('Demo_ArcFfi')(modArcFfiSrc)),
    new Tuple('Demo_Transitive', extractModulePerceusInfo('Demo_Transitive')(modTransitiveFfiSrc)),
    new Tuple('Demo_Opaque', extractModulePerceusInfo('Demo_Opaque')(modOpaqueFfiSrc)),
    new Tuple('Control_Lazy', extractModulePerceusInfo('Control_Lazy')(modControlLazySrc)),
    new Tuple('Data_Lazy', extractModulePerceusInfo('Data_Lazy')(modDataLazySrc)),
    new Tuple('Core_Ast', extractModulePerceusInfo('Core_Ast')(modCoreAstSrc)),
    new Tuple('Mu_Ty', extractModulePerceusInfo('Mu_Ty')(modMuTySrc)),
    new Tuple('Core_MultiUse', extractModulePerceusInfo('Core_MultiUse')(modMultiUseSrc)),
  ]);

  const plan = computePerceusPlan(infos);
  assert.ok(plan.perceusTypes.includes('Demo_Types::Tree'), 'Tree must upgrade to PerceusPtr');
  assert.ok(plan.perceusTypes.includes('Demo_PureFfi::PureWrap'), 'PureWrap must upgrade to PerceusPtr');
  assert.ok(plan.perceusTypes.includes('Control_Lazy::Lazy'), 'Control_Lazy::Lazy must upgrade despite Data_Lazy local struct Lazy');
  assert.ok(plan.perceusTypes.includes('Mu_Ty::Ty'), 'Unrelated Mu_Ty::Ty must NOT be pinned by `use Purs_Core_Ast::ExprType as Ty`');
  assert.ok(!plan.perceusTypes.includes('Core_Ast::ExprType'), 'Aliased Core_Ast::ExprType must be pinned by non-pure FFI');
  assert.ok(!plan.perceusTypes.includes('Core_Ast::CaseGuard'), 'Type-inferred Rc::new(CaseGuard) in non-pure FFI must be pinned');
  assert.ok(!plan.perceusTypes.includes('Demo_Types::LegacyBox'), 'LegacyBox must remain Arc-pinned');
  assert.ok(!plan.perceusTypes.includes('Demo_Types::TransTree'), 'TransTree shared in mixed FFI with LegacyBox must transitively pin to Arc');
  assert.ok(setMember(ordString)('Demo_PureFfi')(plan.pureFfiMods), 'Pure FFI referencing only Perceus ADTs upgrades');
  assert.ok(!setMember(ordString)('Demo_ArcFfi')(plan.pureFfiMods), 'Disqualifying Arc FFI stays Arc');
  assert.ok(!setMember(ordString)('Demo_Transitive')(plan.pureFfiMods), 'FFI touching Arc-pinned LegacyBox must not be marked pure');
  assert.ok(!setMember(ordString)('Demo_Opaque')(plan.pureFfiMods), 'FFI referencing unknown opaque Rc must stay Arc');
  assert.ok(!setMember(ordString)('Data_Lazy')(plan.pureFfiMods), 'FFI defining local opaque struct Lazy must not collide with Control_Lazy::Lazy');
});

test('threadedModuleRust selectively lowers PerceusPtr ADTs, immortal singletons, CAFs, and FFI boundaries', () => {
  const src = `
pub enum Tree { Leaf, Node(i64, std::rc::Rc<Tree>, std::rc::Rc<Tree>) }
purust_core::purust_impl_adt!(Tree);
pub enum LegacyBox { Boxed(i64) }
purust_core::purust_impl_adt!(LegacyBox);

pub fn leaf() -> std::rc::Rc<crate::Tree> {
    std::thread_local! { static __CELL: std::rc::Rc<crate::Tree> = std::rc::Rc::new(crate::Tree::Leaf); } __CELL.with(std::rc::Rc::clone)
}

pub fn default_tree() -> std::rc::Rc<crate::Tree> {
static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<std::rc::Rc<crate::Tree>> = purust_core::module_values::Cell::new();
let slot = &__PURUST_MODULE_VALUE;
slot.get_or_init(|| leaf()).clone()
}

pub fn unbox_both(a: purust_core::Value, b: purust_core::Value) -> (std::rc::Rc<crate::Tree>, std::rc::Rc<crate::LegacyBox>) {
    (a.into_class_shared::<crate::Tree>(), b.into_class_shared::<crate::LegacyBox>())
}

// __PURUST_FFI_BEGIN__
pub fn ffi_keep_arc(x: std::rc::Rc<crate::LegacyBox>) -> std::rc::Rc<crate::LegacyBox> {
    let _lit1 = "// __PURUST_FFI_BEGIN__";
    let _lit2 = "mod __purust_ffi {";
    let _lit3 = "use std::rc::Rc;";
    std::rc::Rc::clone(&x)
}
// __PURUST_FFI_END__
`;

  const lowered = threadedModuleRust('Demo_Mod')(['Demo_Mod::Tree'])(false)(src);
  assert.match(lowered, /purust_core::purust_impl_perceus_adt!\(Tree\);/, 'Tree macro must become Perceus');
  assert.match(lowered, /purust_core::purust_impl_adt!\(LegacyBox\);/, 'LegacyBox macro must remain Arc');
  assert.match(lowered, /perceus_ptr::PerceusPtr<crate::Tree>/, 'Tree refs must become PerceusPtr');
  assert.match(lowered, /std::sync::Arc<crate::LegacyBox>/, 'LegacyBox refs must become Arc');
  assert.match(lowered, /static __CELL: std::sync::OnceLock<perceus_ptr::PerceusPtr<crate::Tree>>/, 'Nullary Perceus singleton must use OnceLock');
  assert.match(lowered, /perceus_ptr::PerceusPtr::new_immortal\(crate::Tree::Leaf\)/, 'Nullary Perceus singleton must be immortal');
  assert.match(lowered, /slot\.get_or_init_immortal\(/, 'CAF returning PerceusPtr must use get_or_init_immortal');
  assert.match(lowered, /a\.into_class_perceus::<crate::Tree>\(\)/, 'Unbox Perceus ADT must use into_class_perceus');
  assert.match(lowered, /b\.into_class_shared::<crate::LegacyBox>\(\)/, 'Unbox Arc ADT must stay into_class_shared');
  assert.match(lowered, /pub fn ffi_keep_arc\(x: std::sync::Arc<crate::LegacyBox>\)/, 'Non-pure FFI must rewrite Rc to Arc');
  assert.ok(lowered.includes('let _lit3 = "use std::rc::Rc;";'), 'Marker strings inside FFI must not corrupt string literal scanning');
});

test('mixed PerceusPtr + Arc ADTs, immortal singletons/CAFs, and PurustFreeze execute safely across threads', () => {
  const shapes = setFromFoldable(foldableArray)(ordString)(['flag,label,num,tag']);
  const prelude = threadedPrelude(codegenPrelude(shapes));

  const src = `${prelude}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;

#[derive(Clone)]
pub enum MyTree {
    Leaf,
    Node {
        id: i64,
        weight: f64,
        flag: bool,
        name: purust_core::PursString,
        meta: purust_core::Value,
        left: perceus_ptr::PerceusPtr<MyTree>,
        right: perceus_ptr::PerceusPtr<MyTree>,
    },
}

impl purust_core::PurustFreeze for MyTree {
    #[inline]
    fn freeze_immortal(&self) {
        if let MyTree::Node { name, meta, left, right, .. } = self {
            name.freeze_immortal();
            meta.freeze_immortal();
            left.freeze_immortal();
            right.freeze_immortal();
        }
    }
}
purust_core::purust_impl_perceus_adt!(MyTree);

#[derive(Clone)]
pub enum LegacyArcAdt {
    Tag(i64, purust_core::PursString),
}

impl purust_core::PurustFreeze for LegacyArcAdt {
    #[inline]
    fn freeze_immortal(&self) {
        let LegacyArcAdt::Tag(_, s) = self;
        s.freeze_immortal();
    }
}
purust_core::purust_impl_adt!(LegacyArcAdt);

fn leaf() -> perceus_ptr::PerceusPtr<MyTree> {
    static LEAF: std::sync::OnceLock<perceus_ptr::PerceusPtr<MyTree>> = std::sync::OnceLock::new();
    perceus_ptr::PerceusPtr::clone(LEAF.get_or_init(|| purust_core::adt_immortal(MyTree::Leaf)))
}

fn caf_tree() -> perceus_ptr::PerceusPtr<MyTree> {
    static CELL: purust_core::module_values::Cell<perceus_ptr::PerceusPtr<MyTree>> =
        purust_core::module_values::Cell::new();
    CELL.get_or_init_immortal("caf_tree", || {
        let rec = Record_flag_label_num_tag::into_value(Record_flag_label_num_tag {
            flag: Some(Value::Bool(true)),
            label: Some(Value::from_utf8("caf-node")),
            num: Some(Value::Number(-0.0)),
            tag: Some(Value::Int(42)),
        });
        purust_core::adt_new(MyTree::Node {
            id: 1,
            weight: f64::INFINITY,
            flag: true,
            name: PursString::from("root-αβ"),
            meta: rec,
            left: leaf(),
            right: purust_core::adt_new(MyTree::Leaf),
        })
    }).clone()
}

fn sum_tree(t: &MyTree) -> i64 {
    match t {
        MyTree::Leaf => 0,
        MyTree::Node { id, left, right, .. } => *id + sum_tree(left) + sum_tree(right),
    }
}

fn main() {
    // 1. Immortal singleton, transitive CAF freeze, and immortal heap hooks
    static HOOK_ENTRIES: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    static HOOK_LEAVES: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    unsafe fn test_enter_heap() -> *mut std::ffi::c_void {
        HOOK_ENTRIES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        0x1234usize as *mut std::ffi::c_void
    }
    unsafe fn test_leave_heap(prev: *mut std::ffi::c_void) {
        assert_eq!(prev as usize, 0x1234usize);
        HOOK_LEAVES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    }
    purust_core::module_values::register_immortal_heap_hooks(test_enter_heap, test_leave_heap);

    let l = leaf();
    assert!(l.is_immortal(), "OnceLock Leaf singleton must be immortal");
    let c = caf_tree();
    assert!(c.is_immortal(), "CAF tree must be immortal");
    if let MyTree::Node { meta, right, .. } = &*c {
        assert!(right.is_immortal(), "Child PerceusPtr inside CAF must be transitively immortal");
        assert_eq!(meta.__purust_borrow_tag().unwrap_int(), 42);
    }
    assert!(HOOK_ENTRIES.load(std::sync::atomic::Ordering::Relaxed) >= 1, "CAF init must invoke immortal heap enter hook");
    assert_eq!(
        HOOK_ENTRIES.load(std::sync::atomic::Ordering::Relaxed),
        HOOK_LEAVES.load(std::sync::atomic::Ordering::Relaxed),
        "Every immortal heap enter must balance with leave"
    );

    // 2. Mixed Value::box_shared + into_class_perceus / into_class + make_mut / unwrap_or_clone_fast
    let v_perceus = Value::box_shared(c.clone());
    assert!(matches!(v_perceus, Value::FastPerceus(_)), "Perceus ADT must box as Value::FastPerceus");
    let unboxed_p: perceus_ptr::PerceusPtr<MyTree> = v_perceus.into_class_perceus::<MyTree>();
    assert!(purust_core::adt_ptr_eq(&c, &unboxed_p));

    let arc_val = purust_core::adt_new(LegacyArcAdt::Tag(99, PursString::from("legacy")));
    let v_arc = Value::box_shared(arc_val.clone());
    assert!(matches!(v_arc, Value::FastClass(_)), "Arc-pinned ADT must box as Value::FastClass");
    let unboxed_a: std::sync::Arc<LegacyArcAdt> = v_arc.into_class_shared::<LegacyArcAdt>();
    assert!(purust_core::adt_ptr_eq(&arc_val, &unboxed_a));

    // Unique COW mutation via adt_make_mut on PerceusPtr
    let mut owned = purust_core::adt_new(MyTree::Node {
        id: 10,
        weight: f64::NAN,
        flag: false,
        name: PursString::from("dynamic-node"),
        meta: Record_flag_label_num_tag::into_value(Record_flag_label_num_tag {
            flag: Some(Value::Bool(false)),
            label: Some(Value::from_utf8("inner-rec")),
            num: Some(Value::Number(3.5)),
            tag: Some(Value::Int(7)),
        }),
        left: c.clone(),
        right: purust_core::adt_new(MyTree::Node {
            id: 20,
            weight: -0.0,
            flag: true,
            name: PursString::from("right-branch"),
            meta: Value::box_shared(arc_val.clone()),
            left: leaf(),
            right: leaf(),
        }),
    });
    if let MyTree::Node { id, .. } = purust_core::adt_make_mut(&mut owned) {
        *id += 5;
    }
    assert_eq!(sum_tree(&owned), 36);
    assert!(!owned.is_immortal(), "Fresh dynamic node starts mutable/non-immortal");

    // 3. Recursive PurustFreeze makes the entire graph immortal (ADT + Record + PursString)
    purust_core::freeze_immortal(&owned);
    assert!(owned.is_immortal(), "Root must be immortal after freeze_immortal");
    if let MyTree::Node { right, weight, .. } = &*owned {
        assert!(right.is_immortal(), "Child PerceusPtr node must be recursively immortal");
        assert!(weight.is_nan(), "NaN payload preserved");
    }

    // 4. Multi-threaded stress: 8 threads clone/drop/box/unbox the frozen graph 5,000 times
    std::thread::scope(|s| {
        for _ in 0..8 {
            let shared = owned.clone();
            s.spawn(move || {
                for _ in 0..5_000 {
                    let g = shared.clone();
                    let boxed = Value::box_shared(g);
                    let unboxed = boxed.into_class_perceus::<MyTree>();
                    assert_eq!(sum_tree(&unboxed), 36);
                    if let MyTree::Node { meta, right, .. } = &*unboxed {
                        assert_eq!(meta.__purust_borrow_tag().unwrap_int(), 7);
                        if let MyTree::Node { meta: rmeta, weight: rw, .. } = &**right {
                            assert!(rw.is_sign_negative() && *rw == 0.0);
                            let la = rmeta.clone().into_class_shared::<LegacyArcAdt>();
                            let LegacyArcAdt::Tag(n, _) = &*la;
                            assert_eq!(*n, 99);
                        }
                    }
                }
            });
        }
    });
    assert!(owned.is_immortal(), "Graph remains immortal after multi-threaded stress");

    // 5. Macro hygiene: a user ADT named Result must not shadow std::result::Result
    //    inside purust_impl_adt! or purust_impl_perceus_adt!.
    mod shadowed_perceus {
        #[derive(Clone)]
        pub enum Result { Pass(i64), Fail(purust_core::PursString) }
        impl purust_core::PurustFreeze for Result {}
        purust_core::purust_impl_perceus_adt!(Result);
    }
    mod shadowed_arc {
        #[derive(Clone)]
        pub enum Result { Pass(i64) }
        impl purust_core::PurustFreeze for Result {}
        purust_core::purust_impl_adt!(Result);
    }
    let vp = Value::box_shared(purust_core::adt_new(shadowed_perceus::Result::Pass(42)));
    let up = vp.into_class_perceus::<shadowed_perceus::Result>();
    assert!(matches!(&*up, shadowed_perceus::Result::Pass(42)));
    let va = Value::box_shared(std::sync::Arc::new(shadowed_arc::Result::Pass(7)));
    let ua = va.into_class_shared::<shadowed_arc::Result>();
    assert!(matches!(&*ua, shadowed_arc::Result::Pass(7)));
}
`;

  const dir = mkdtempSync(join(tmpdir(), 'purust-perceus-threaded-'));
  try {
    const rsPath = join(dir, 'main.rs');
    const binPath = join(dir, 'main');
    writeFileSync(rsPath, src, 'utf8');
    const comp = spawnSync(
      'rustc',
      ['--edition=2021', '-O', '--cfg', 'feature="threaded"', rsPath, '-o', binPath],
      { encoding: 'utf8' }
    );
    assert.equal(comp.status, 0, `rustc failed:\n${comp.stderr}`);
    const run = spawnSync(binPath, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, `binary failed:\n${run.stdout}\n${run.stderr}`);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('PerceusLowering keeps FFI pure when use std::rc::Rc has no bare Rc:: calls alongside Value::Int32Array and std::rc::Rc::new wrappers', () => {
  const maybeSrc = `
pub enum Maybe { Nothing, Just(purust_core::Value) }
purust_core::purust_impl_adt!(Maybe);
`;
  const cpSrc = `
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
use Purs_Data_Maybe::Maybe;
pub fn check(m: Rc<Maybe>, v: purust_core::Value) -> Rc<Maybe> {
    if let purust_core::Value::Int32Array(_ints) = v.resolve() { return m; }
    m
}
pub fn wrap(f: purust_core::Func1<i64, i64>) -> purust_core::Func1<i64, i64> {
    purust_core::Func1::Shared(std::rc::Rc::new(move |x| f.invoke(x)))
}
// __PURUST_FFI_END__
`;
  const mods = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_Maybe', extractModulePerceusInfo('Data_Maybe')(maybeSrc)),
    new Tuple('Data_String_CodePoints', extractModulePerceusInfo('Data_String_CodePoints')(cpSrc)),
  ]);
  const plan = computePerceusPlan(mods);
  assert.equal(setMember(ordString)('Data_String_CodePoints')(plan.pureFfiMods), true);
  assert.equal(plan.perceusTypes.includes('Data_Maybe::Maybe'), true);
  const lowered = threadedModuleRust('Data_String_CodePoints')(plan.perceusTypes)(true)(cpSrc);
  assert.match(lowered, /use ::perceus_ptr::PerceusPtr as Rc;/);
  assert.match(lowered, /Func1::Shared\(std::sync::Arc::new\(/);
});

test('PerceusLowering upgrades explicit std::rc::Rc FFI with Rc::ptr_eq, Rc::new(Adt::...), and Value::Array(Vec::new())', () => {
  const typeSrc = `
pub enum AstType { TInt, TStr }
purust_core::purust_impl_adt!(AstType);
pub enum AstMap { Leaf }
purust_core::purust_impl_adt!(AstMap);
`;
  const memoSrc = `
pub enum CompKey { CompKey(i64, std::rc::Rc<Purs_Demo_Ast::AstType>) }
purust_core::purust_impl_adt!(CompKey);
// __PURUST_FFI_BEGIN__
pub fn same_ref(a: std::rc::Rc<Purs_Demo_Ast::AstType>, b: std::rc::Rc<Purs_Demo_Ast::AstType>) -> bool {
    std::rc::Rc::ptr_eq(&a, &b)
}
pub fn mk_key(_m: std::rc::Rc<Purs_Demo_Ast::AstMap>, t: std::rc::Rc<Purs_Demo_Ast::AstType>) -> (purust_core::Value, std::rc::Rc<CompKey>) {
    let arr = purust_core::Value::Array(std::rc::Rc::new(Vec::new()));
    let key = std::rc::Rc::new(CompKey::CompKey(1, t));
    (arr, key)
}
// __PURUST_FFI_END__
`;
  const unsafeVarSrc = `
pub enum UnsafeVarAdt { Uv(i64) }
purust_core::purust_impl_adt!(UnsafeVarAdt);
// __PURUST_FFI_BEGIN__
pub fn wrap_var(x: UnsafeVarAdt) -> std::rc::Rc<UnsafeVarAdt> {
    std::rc::Rc::new(x)
}
// __PURUST_FFI_END__
`;
  const mods = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Demo_Ast', extractModulePerceusInfo('Demo_Ast')(typeSrc)),
    new Tuple('Demo_Memo', extractModulePerceusInfo('Demo_Memo')(memoSrc)),
    new Tuple('Demo_UnsafeVar', extractModulePerceusInfo('Demo_UnsafeVar')(unsafeVarSrc)),
  ]);
  const plan = computePerceusPlan(mods);
  assert.equal(setMember(ordString)('Demo_Memo')(plan.pureFfiMods), true, 'Explicit std::rc::Rc FFI with ptr_eq and explicit ADT new must be pure');
  assert.equal(plan.perceusTypes.includes('Demo_Ast::AstType'), true, 'AstType must upgrade to PerceusPtr');
  assert.equal(plan.perceusTypes.includes('Demo_Ast::AstMap'), true, 'AstMap must upgrade to PerceusPtr');
  assert.equal(plan.perceusTypes.includes('Demo_Memo::CompKey'), true, 'CompKey must upgrade to PerceusPtr');
  assert.equal(setMember(ordString)('Demo_UnsafeVar')(plan.pureFfiMods), false, 'Rc::new(var) without use std::rc::Rc must stay conservatively Arc');
  assert.equal(plan.perceusTypes.includes('Demo_UnsafeVar::UnsafeVarAdt'), false, 'UnsafeVarAdt must remain Arc-pinned');

  const lowered = threadedModuleRust('Demo_Memo')(plan.perceusTypes)(true)(memoSrc);
  assert.match(lowered, /perceus_ptr::PerceusPtr<Purs_Demo_Ast::AstType>/);
  assert.match(lowered, /perceus_ptr::PerceusPtr<Purs_Demo_Ast::AstMap>/);
  assert.match(lowered, /perceus_ptr::PerceusPtr<CompKey>/);
  assert.match(lowered, /purust_core::adt_ptr_eq\(&a, &b\)/);
  assert.match(lowered, /Value::Array\(std::sync::Arc::new\(Vec::new\(\)\)\)/, 'Non-ADT Vec::new must stay Arc::new');
  assert.match(lowered, /purust_core::adt_new\(CompKey::CompKey\(1, t\)\)/, 'Explicit Perceus ADT new must become adt_new');
});

test('threadedModuleRust rewrites Cell<Value>/Cell<PursString>/memoizedWithRef to get_or_init_immortal', () => {
  const src = `
pub enum Dummy { D }
purust_core::purust_impl_adt!(Dummy);
pub fn caf_val() -> purust_core::Value {
static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<purust_core::Value> = purust_core::module_values::Cell::new();
let slot = &__PURUST_MODULE_VALUE;
slot.get_or_init("caf_val", || purust_core::Value::Int(1)).clone()
}
pub fn caf_ref() -> i64 {
static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<purust_core::PursString> = purust_core::module_values::Cell::new();
let slot = &__PURUST_MODULE_VALUE;
let __r: &purust_core::PursString = slot.get_or_init("caf_ref", || purust_core::PursString::from("hi"));
__r.len() as i64
}
`;
  const lowered = threadedModuleRust('Demo_Caf')(['Demo_Caf::Dummy'])(false)(src);
  assert.match(lowered, /slot\.get_or_init_immortal\("caf_val"/);
  assert.match(lowered, /let __r: &purust_core::PursString = slot\.get_or_init_immortal\("caf_ref"/);
});

test('threadedModuleRust upgrades __PURUST_CONST_CTOR and __PURUST_CONST_REC (including braces inside string literals) to immortal OnceLock', () => {
  const src = `
pub enum Lit { L(purust_core::PursString) }
purust_core::purust_impl_adt!(Lit);
pub fn mk_const() -> (std::rc::Rc<Lit>, purust_core::Value) {
    let a = { std::thread_local! { static __PURUST_CONST_CTOR: std::cell::OnceCell<std::rc::Rc<Lit>> = const { std::cell::OnceCell::new() }; } __PURUST_CONST_CTOR.with(|__slot| __slot.get_or_init(|| { std::rc::Rc::new(Lit::L(const { purust_core::PursString::from_static_inline_ascii("{brace}") })) }).clone()) };
    let b = { std::thread_local! { static __PURUST_CONST_REC: std::cell::OnceCell<purust_core::Value> = const { std::cell::OnceCell::new() }; } __PURUST_CONST_REC.with(|__slot| __slot.get_or_init(|| { purust_core::Record_a::into_value(Record_a { ..Default::default() }) }).clone()) };
    (a, b)
}
`;
  const lowered = threadedModuleRust('Demo_Lit')(['Demo_Lit::Lit'])(false)(src);
  assert.match(lowered, /static __PURUST_CONST_CTOR: std::sync::OnceLock<perceus_ptr::PerceusPtr<Lit>>/);
  assert.match(lowered, /static __PURUST_CONST_REC: std::sync::OnceLock<purust_core::Value>/);
  assert.match(lowered, /with_immortal_heap/);
  assert.match(lowered, /PurustFreeze::freeze_immortal/);
  assert.ok(lowered.includes('"{brace}"'), 'String literal containing braces must remain intact');
  assert.ok(!lowered.includes('std::thread_local!'), 'All __PURUST_CONST_* thread_locals must upgrade in threaded mode');
});
