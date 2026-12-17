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
            right: leaf(),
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
    // 1. Immortal singleton and CAF checks
    let l = leaf();
    assert!(l.is_immortal(), "OnceLock Leaf singleton must be immortal");
    let c = caf_tree();
    assert!(c.is_immortal(), "CAF tree must be immortal");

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
