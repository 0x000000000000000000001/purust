// Regression tests for:
// 1. Idiomatic FFI Int return 32-bit signed truncation (i64/isize/u64/u32/usize).
// 2. fast_exn PureBoundaryGuard across idiomatic and legacy Effect/EffectFn FFI.
// 3. PerceusLowering disqualifying Rc->PerceusPtr when FFI uses ::Shared(/NativeRecord/NativeArray/PurustSTBuf::Boxed.
// 4. LetRecGeneral/LetRecRefine self-capture across EffectBind boundaries without E0434.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { fromFoldable as mapFromFoldable, empty as emptyMap } from '../../output/Data.Map/index.js';
import { fromFoldable as setFromFoldable, empty as emptySet, member as setMember } from '../../output/Data.Set/index.js';
import { foldableArray } from '../../output/Data.Foldable/index.js';
import { ordString } from '../../output/Data.Ord/index.js';
import { Just } from '../../output/Data.Maybe/index.js';
import { Tuple } from '../../output/Data.Tuple/index.js';
import {
  ADT, Any, Func, Int, LitInt, Unit,
} from '../../output/PureScript.Backend.Optimizer.CoreFn/index.js';
import {
  Abs, App, EffectBind, EffectDefer, EffectPure, LetRec, Lit, Local, Typed,
} from '../../output/PureScript.Backend.Optimizer.Syntax/index.js';
import { adaptFfi } from '../../output/Purust.IdiomaticFfi/index.js';
import { codegenModule, codegenPrelude } from '../../output/Purust.CodeGen/index.js';
import { computePerceusPlan, extractModulePerceusInfo } from '../../output/Purust.PerceusLowering/index.js';

const runtime = fileURLToPath(new URL('../../runtime/perceus_ptr/src/lib.rs', import.meta.url));

const baseCfg = {
  modName: 'Demo',
  modPrefix: 'Demo_',
  threaded: false,
  valueEnums: emptyMap,
  fieldRenames: emptyMap,
  knownRecordShapes: emptySet,
  foreignDataNames: [],
};

const mkForeigns = (entries) =>
  mapFromFoldable(ordString)(foldableArray)(entries.map(([k, ty]) => new Tuple(k, new Just(ty))));

const effTy = (inner) => new ADT('Effect', ['Effect', 'Effect'], [inner]);
const effFn1Ty = (a, r) => new ADT('EffectFn1', ['Effect', 'Uncurried', 'EffectFn1'], [a, r]);
const fn2Ty = (a, b, r) => new ADT('Fn2', ['Data', 'Function', 'Uncurried', 'Fn2'], [a, b, r]);

test('idiomatic FFI wraps wide Rust integer returns to signed 32-bit PureScript Int', () => {
  const binInt = new Func([Int.value, Int.value], Int.value);
  const unInt = new Func([Int.value], Int.value);
  const rust = `
pub fn addI64(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn fromU64(x: i64) -> u64 { (x as u64).wrapping_add(3_000_000_000) }
pub fn fromIsize(x: i64) -> isize { (x as isize).wrapping_mul(1_000_000) }
`;
  const res = adaptFfi(baseCfg)(mkForeigns([
    ['addI64', binInt],
    ['fromU64', unInt],
    ['fromIsize', unInt],
  ]))(rust);
  assert.equal(res.isIdiomatic, true);
  assert.match(res.code, /__purust_ffi::addI64\(a0, a1\)/);
  assert.match(res.code, /\(\(__res\) as i32\) as i64/);

  const dir = mkdtempSync(join(tmpdir(), 'purust-ffi-int32-'));
  try {
    const src = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${res.code}
fn main() {
  assert_eq!(Demo_addI64(2_000_000_000, 666_866_670), -1_628_100_626);
  assert_eq!(Demo_addI64(2_147_483_647, 1), -2_147_483_648);
  assert_eq!(Demo_fromU64(0), -1_294_967_296);
  assert_eq!(Demo_fromIsize(3000), -1_294_967_296);
}
`;
    const rs = join(dir, 'main.rs');
    const bin = join(dir, 'main');
    writeFileSync(rs, src, 'utf8');
    const comp = spawnSync('rustc', ['--edition=2021', rs, '-o', bin], { encoding: 'utf8' });
    assert.equal(comp.status, 0, comp.stderr);
    const run = spawnSync(bin, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('idiomatic and legacy Effect FFI enter PureBoundaryGuard so nested catch_unwind works inside fast_exn', () => {
  const idiomaticRust = `
pub fn probe(x: i64) -> i64 {
    let caught = std::panic::catch_unwind(|| {
        if super::outer_exn_mode_active() {
            1
        } else {
            panic!("boom")
        }
    });
    if caught.is_err() { x + 1 } else { -1 }
}
`;
  const idRes = adaptFfi(baseCfg)(mkForeigns([['probe', new Func([Int.value], effTy(Int.value))]]))(idiomaticRust);
  assert.equal(idRes.isIdiomatic, true);
  assert.match(idRes.code, /purust_core::fast_exn::PureBoundaryGuard::enter\(\)/);

  const awareRust = `
pub fn awareProbe() -> i64 {
    if purust_core::fast_exn::is_active() { 1 } else { 0 }
}
`;
  const awareRes = adaptFfi(baseCfg)(mkForeigns([['awareProbe', effTy(Int.value)]]))(awareRust);
  assert.equal(awareRes.isIdiomatic, true);
  assert.doesNotMatch(awareRes.code, /PureBoundaryGuard::enter/);

  const legacyRust = `
pub fn Demo_legacyEff() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|_| {
        if outer_exn_mode_active() {
            crate::Value::Int(-1)
        } else {
            crate::Value::Int(42)
        }
    })))
}
pub fn Demo_legacyEffFn1() -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(|x| {
        if outer_exn_mode_active() {
            crate::Value::Int(-1)
        } else {
            x
        }
    })))
}
pub fn Demo_legacyFn2Eff() -> crate::UnknownType {
    crate::Value::Func2(crate::Func2::Shared(std::rc::Rc::new(|a, _b| {
        crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
            if outer_exn_mode_active() {
                crate::Value::Int(-1)
            } else {
                a.clone()
            }
        })))
    })))
}
`;
  const legRes = adaptFfi(baseCfg)(mkForeigns([
    ['legacyEff', effTy(Int.value)],
    ['legacyEffFn1', effFn1Ty(Int.value, Int.value)],
    ['legacyFn2Eff', fn2Ty(Int.value, Int.value, effTy(Int.value))],
  ]))(legacyRust);
  assert.equal(legRes.isIdiomatic, false);
  assert.match(legRes.code, /purust_core::ffi_fast_exn::guard_effect_thunk/);
  assert.match(legRes.code, /purust_core::ffi_fast_exn::guard_effect_fn_1/);
  assert.match(legRes.code, /purust_core::ffi_fast_exn::guard_fn_effect_thunk_2/);

  const dir = mkdtempSync(join(tmpdir(), 'purust-ffi-fast-exn-'));
  try {
    const src = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
pub fn outer_exn_mode_active() -> bool { purust_core::fast_exn::is_active() }
${idRes.code}
${legRes.code}
fn main() {
  let _active = purust_core::fast_exn::CatchGuard::enter();
  assert!(purust_core::fast_exn::is_active());
  assert_eq!(Demo_probe__eff(9).unwrap_int(), 10);
  assert_eq!(Demo_legacyEff().call_func1(Value::Unit).unwrap_int(), 42);
  assert_eq!(Demo_legacyEffFn1().call_func1(Value::Int(7)).unwrap_int(), 7);
  assert_eq!(Demo_legacyFn2Eff().call_func2(Value::Int(13), Value::Int(0)).call_func1(Value::Unit).unwrap_int(), 13);
  assert!(purust_core::fast_exn::is_active());
}
`;
    const rs = join(dir, 'main.rs');
    const bin = join(dir, 'main');
    writeFileSync(rs, src, 'utf8');
    const comp = spawnSync('rustc', ['--edition=2021', rs, '-o', bin], { encoding: 'utf8' });
    assert.equal(comp.status, 0, comp.stderr);
    const run = spawnSync(bin, [], { encoding: 'utf8' });
    assert.equal(run.status, 0, run.stderr);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('PerceusLowering disqualifies ADTs in FFI modules using Rc alias with ::Shared( or NativeRecord/Array', () => {
  const dtSrc = `
pub enum DateTime { DateTime(i64) }
purust_core::purust_impl_adt!(DateTime);
// __PURUST_FFI_BEGIN__
use std::rc::Rc;
pub fn make_cb() -> purust_core::Value {
    let _d = Rc::new(DateTime::DateTime(1));
    purust_core::Value::Func1(purust_core::Func1::Shared(Rc::new(|x| x)))
}
// __PURUST_FFI_END__
`;
  const safeSrc = `
pub enum SafeBox { SafeBox(i64) }
purust_core::purust_impl_adt!(SafeBox);
`;
  const mods = mapFromFoldable(ordString)(foldableArray)([
    new Tuple('Data_DateTime', extractModulePerceusInfo('Data_DateTime')(dtSrc)),
    new Tuple('Data_Safe', extractModulePerceusInfo('Data_Safe')(safeSrc)),
  ]);
  const plan = computePerceusPlan(mods);
  assert.equal(setMember(ordString)('Data_DateTime')(plan.pureFfiMods), false);
  assert.equal(plan.perceusTypes.includes('Data_DateTime::DateTime'), false);
  assert.equal(plan.perceusTypes.includes('Data_Safe::SafeBox'), true);
});

test('LetRec self-captured inside EffectBind closure compiles without E0434', () => {
  const local = (name, level) => new Local(new Just(name), level);
  const param = (name, level) => new Tuple(new Just(name), level);
  const intLit = (n) => new Lit(new LitInt(n));

  // let rec go = \x -> EffectDefer (EffectBind _ (EffectPure x) (EffectPure (go x)))
  // in go
  // Captures outer param `base` and references `go` inside an EffectBind continuation.
  const goFnTy = new Func([Int.value], effTy(Int.value));
  const outerTy = new Func([Int.value], goFnTy);
  const goBody = new Abs([param('x', 1)],
    new EffectDefer(
      new EffectBind(new Just('k'), 2,
        new EffectPure(local('base', 0)),
        new EffectPure(new App(local('go', 3), [local('k', 2)])),
      ),
    ),
  );
  const outer = new Typed(outerTy, new Abs([param('base', 0)],
    new LetRec(3, [new Tuple('go', new Typed(goFnTy, goBody))],
      local('go', 3),
    ),
  ));

  const generated = codegenModule(emptyMap)(emptyMap)(
    { name: 'LetRecEffCap', dataDecls: [], classDecls: [] },
  )({ name: 'LetRecEffCap', bindings: [{ recursive: false, bindings: [new Tuple('mk', outer)] }] });

  const dir = mkdtempSync(join(tmpdir(), 'purust-letrec-eff-'));
  try {
    const src = `${codegenPrelude(emptySet)}
extern crate self as purust_core;
#[path = ${JSON.stringify(runtime)}] mod perceus_ptr;
${generated}
fn main() {
  let _f = LetRecEffCap_mk(5);
}
`;
    const rs = join(dir, 'main.rs');
    const bin = join(dir, 'main');
    writeFileSync(rs, src, 'utf8');
    const comp = spawnSync('rustc', ['--edition=2021', rs, '-o', bin], { encoding: 'utf8' });
    assert.equal(comp.status, 0, comp.stderr);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
