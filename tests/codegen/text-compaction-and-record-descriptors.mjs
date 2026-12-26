// Multi-type codegen and runtime regression test for binary __TEXT compaction:
// - Data-driven RecordVTable descriptors (RecordFieldDesc): borrow, borrow_id,
//   set_or_widen (unique COW, aliased COW, type-mismatch widening, new-field widening),
//   fields, merge_into, freeze_immortal, and __purust_materialize_*
// - Outlined Value::clone_heap / Value::drop_heap with inline is_copy_value fast path
// - Single-body nested closed-record lets (no exponential 2^k branch duplication)
// - Non-generic boxed array helpers (__purust_map_boxed_cow, __purust_map_boxed_borrow,
//   __purust_for_each_boxed_ref, __purust_any_boxed, __purust_all_boxed,
//   __purust_filter_any_ref / __purust_filter_any_owned)
// - Multi-type coverage: Int, Number (NaN, -0.0, +0.0, +/-Inf), String, Boolean,
//   Record, ADT, newtype, plus aliasing/COW preservation in both Rc and Arc (--threaded) modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

function runPurust(dir, args) {
  const res = spawnSync(launcher, args, {
    cwd: dir,
    encoding: 'utf8',
    env: { ...process.env, PURUST_JS: '1' },
  });
  assert.equal(res.status, 0, `purust failed:\nSTDOUT:\n${res.stdout}\nSTDERR:\n${res.stderr}`);
  return res;
}

test('Text compaction: data-driven RecordVTable, Value clone_heap/drop_heap, non-generic array helpers, and multi-type semantics', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-text-compact-'));
  try {
    mkdirSync(join(dir, 'src/Data/Array'), { recursive: true });
    mkdirSync(join(dir, 'src/Record'), { recursive: true });
    mkdirSync(join(dir, 'src/Effect'), { recursive: true });

    writeFileSync(join(dir, 'src/Data/Unit.purs'), `module Data.Unit (Unit, unit) where
foreign import data Unit :: Type
foreign import unit :: Unit
`);
    writeFileSync(join(dir, 'src/Data/Unit.rs'), `pub fn Data_Unit_unit() -> () { () }
`);

    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..)) where
data Maybe a = Nothing | Just a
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

    writeFileSync(join(dir, 'src/Data/Functor.purs'), `module Data.Functor (arrayMap) where
foreign import arrayMap :: forall a b. (a -> b) -> Array a -> Array b
`);
    writeFileSync(join(dir, 'src/Data/Functor.rs'), `pub fn Data_Functor_arrayMap(f: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    let mut out = Vec::with_capacity(arr.array_len());
    for el in arr.array_iter() { out.push(f.call_func1(el)); }
    crate::mk_array(out)
}
`);

    writeFileSync(join(dir, 'src/Data/Foldable.purs'), `module Data.Foldable (foldlArray) where
foreign import foldlArray :: forall a b. (b -> a -> b) -> b -> Array a -> b
`);
    writeFileSync(join(dir, 'src/Data/Foldable.rs'), `pub fn Data_Foldable_foldlArray(f: crate::UnknownType, init: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    let mut acc = init;
    for el in arr.array_iter() { acc = f.call_func1(acc).call_func1(el); }
    acc
}
`);

    writeFileSync(join(dir, 'src/Data/Array.purs'), `module Data.Array (filter, any, all, length) where
foreign import filter :: forall a. (a -> Boolean) -> Array a -> Array a
foreign import any :: forall a. (a -> Boolean) -> Array a -> Boolean
foreign import all :: forall a. (a -> Boolean) -> Array a -> Boolean
foreign import length :: forall a. Array a -> Int
`);
    writeFileSync(join(dir, 'src/Data/Array.rs'), `pub fn Data_Array_filter(p: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    let mut out = Vec::with_capacity(arr.array_len());
    for el in arr.array_iter() { if p.call_func1(el.clone()).unwrap_bool() { out.push(el); } }
    crate::mk_array(out)
}
pub fn Data_Array_any(p: crate::UnknownType, arr: crate::UnknownType) -> bool {
    for el in arr.array_iter() { if p.call_func1(el).unwrap_bool() { return true; } }
    false
}
pub fn Data_Array_all(p: crate::UnknownType, arr: crate::UnknownType) -> bool {
    for el in arr.array_iter() { if !p.call_func1(el).unwrap_bool() { return false; } }
    true
}
pub fn Data_Array_length(arr: crate::UnknownType) -> i64 {
    arr.array_len() as i64
}
`);

    writeFileSync(join(dir, 'src/Effect.purs'), `module Effect (Effect) where
foreign import data Effect :: Type -> Type
`);
    writeFileSync(join(dir, 'src/Effect/Console.purs'), `module Effect.Console (log) where
import Effect (Effect)
import Data.Unit (Unit)
foreign import log :: String -> Effect Unit
`);
    writeFileSync(join(dir, 'src/Effect/Console.rs'), `pub fn Effect_Console_log(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| { println!("{}", s.as_str()); purust_core::Value::Unit })))
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main where

import Effect (Effect)
import Effect.Console (log)
import Data.Unit (Unit)
import Data.Functor (arrayMap)
import Data.Foldable (foldlArray)
import Data.Array as Arr
import Record.Unsafe (unsafeGet, unsafeSet)

foreign import eqInt :: Int -> Int -> Boolean
foreign import addInt :: Int -> Int -> Int
foreign import eqNum :: Number -> Number -> Boolean
foreign import addNum :: Number -> Number -> Number
foreign import divNum :: Number -> Number -> Number
foreign import negNum :: Number -> Number
foreign import isNaN :: Number -> Boolean
foreign import isNegZero :: Number -> Boolean
foreign import isPosInf :: Number -> Boolean
foreign import isNegInf :: Number -> Boolean
foreign import eqStr :: String -> String -> Boolean
foreign import catStr :: String -> String -> String
foreign import assertTrue :: String -> Boolean -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import runRustDescriptorChecks :: Entry -> ScalarBox -> Effect Unit

data Tag = TAlpha | TBeta Int | TGamma String Number

newtype WrappedId = WrappedId Int

type ScalarBox =
  { flag :: Boolean
  , id :: Int
  , label :: String
  , score :: Number
  }

type Entry =
  { id :: Int
  , score :: Number
  , label :: String
  , flag :: Boolean
  , tag :: Tag
  , wid :: WrappedId
  }

-- Five nested closed-record lets (must not duplicate 2^5 = 32x)
nestedClosedLets :: Entry -> Entry -> Entry -> Entry -> Entry -> Int
nestedClosedLets a b c d e =
  let r1 = if a.flag then a else b
      r2 = if b.flag then b else c
      r3 = if c.flag then c else d
      r4 = if d.flag then d else e
      r5 = if e.flag then e else a
  in addInt (addInt (addInt r1.id r2.id) (addInt r3.id r4.id)) r5.id

-- Heavy map body (> 120 chars) exercising __purust_map_boxed_borrow / __purust_map_boxed_cow
mapEntriesBorrow :: Array Entry -> Array Entry
mapEntriesBorrow xs =
  arrayMap (\\e ->
    let bonus = case e.tag of
          TAlpha -> 1
          TBeta n -> addInt n 2
          TGamma _ _ -> 3
        nextLabel = if e.flag then catStr e.label ":on" else catStr e.label ":off"
    in e { id = addInt e.id bonus, label = nextLabel }
  ) xs

-- Heavy filter body (> 120 chars) exercising __purust_filter_any_*
filterEntries :: Array Entry -> Array Entry
filterEntries xs =
  Arr.filter (\\e ->
    let tagOk = case e.tag of
          TAlpha -> e.flag
          TBeta n -> eqInt (addInt n 1) 11
          TGamma s _ -> eqStr s "keep"
    in if tagOk then true else eqInt e.id 42
  ) xs

-- Heavy foldl with record accumulator (> 200 chars) exercising __purust_for_each_boxed_ref
foldEntriesRecAcc :: Array Entry -> { sumId :: Int, sumScore :: Number, concatLbl :: String, activeCount :: Int }
foldEntriesRecAcc xs =
  foldlArray (\\acc e ->
    let dId = case e.tag of
          TAlpha -> e.id
          TBeta n -> addInt e.id n
          TGamma _ _ -> addInt e.id 5
        dScore = if isNaN e.score then 0.0 else e.score
        nextCount = if e.flag then addInt acc.activeCount 1 else acc.activeCount
        nextLbl = if e.flag then catStr acc.concatLbl (catStr "," e.label) else acc.concatLbl
    in { sumId: addInt acc.sumId dId
       , sumScore: addNum acc.sumScore dScore
       , concatLbl: nextLbl
       , activeCount: nextCount
       }
  ) { sumId: 0, sumScore: 0.0, concatLbl: "", activeCount: 0 } xs

-- Heavy any/all bodies (> 100 chars) exercising __purust_any_boxed / __purust_all_boxed
anyHasGammaNegZero :: Array Entry -> Boolean
anyHasGammaNegZero xs =
  Arr.any (\\e ->
    case e.tag of
      TGamma s v -> if eqStr s "neg0" then isNegZero v else false
      TBeta n -> eqInt n 9999
      TAlpha -> false
  ) xs

allNonEmptyLabels :: Array Entry -> Boolean
allNonEmptyLabels xs =
  Arr.all (\\e ->
    let okTag = case e.tag of
          TAlpha -> true
          TBeta n -> if eqInt n (-999) then false else true
          TGamma s _ -> if eqStr s "" then false else true
    in if okTag then (if eqStr e.label "" then false else true) else false
  ) xs

-- Dynamic record update + widening via Record.Unsafe
updateAndWiden :: Entry -> { id :: Int, score :: Number, label :: String, flag :: Boolean, tag :: Tag, wid :: WrappedId, extra :: String }
updateAndWiden e =
  let updated = unsafeSet "id" 777 e
  in unsafeSet "extra" "widened" updated

main :: Effect Unit
main =
  let e1 = { id: 10, score: negNum 0.0, label: "a", flag: true, tag: TAlpha, wid: WrappedId 1 }
      e2 = { id: 20, score: 2.5, label: "b", flag: false, tag: TBeta 10, wid: WrappedId 2 }
      e3 = { id: 30, score: divNum 0.0 0.0, label: "c", flag: true, tag: TGamma "neg0" (negNum 0.0), wid: WrappedId 3 }
      e4 = { id: 42, score: divNum 1.0 0.0, label: "d", flag: false, tag: TGamma "keep" (divNum (negNum 1.0) 0.0), wid: WrappedId 4 }
      e5 = { id: 50, score: 0.0, label: "e", flag: true, tag: TAlpha, wid: WrappedId 5 }
      arr = [ e1, e2, e3, e4, e5 ]
      -- Keep arr aliased to verify COW preserves original!
      mapped = mapEntriesBorrow arr
      filtered = filterEntries arr
      folded = foldEntriesRecAcc [ e1, e2, e3, e5 ]
      widened = updateAndWiden e1
      nested = nestedClosedLets e1 e2 e3 e4 e5
      sbox = { flag: true, id: 123, label: "hello", score: negNum 0.0 }
  in seqEff (assertTrue "nestedClosedLets" (eqInt nested 170))
     (seqEff (assertTrue "cow original preserved" (eqInt (unsafeGet "id" e1) 10))
     (seqEff (assertTrue "mapped len" (eqInt (Arr.length mapped) 5))
     (seqEff (assertTrue "filtered len" (eqInt (Arr.length filtered) 4))
     (seqEff (assertTrue "folded sumId" (eqInt folded.sumId 125))
     (seqEff (assertTrue "folded sumScore" (eqNum folded.sumScore 2.5))
     (seqEff (assertTrue "folded concatLbl" (eqStr folded.concatLbl ",a,c,e"))
     (seqEff (assertTrue "folded activeCount" (eqInt folded.activeCount 3))
     (seqEff (assertTrue "anyHasGammaNegZero" (anyHasGammaNegZero arr))
     (seqEff (assertTrue "allNonEmptyLabels" (allNonEmptyLabels arr))
     (seqEff (assertTrue "negZero preserved" (isNegZero e1.score))
     (seqEff (assertTrue "NaN preserved" (isNaN e3.score))
     (seqEff (assertTrue "posInf preserved" (isPosInf e4.score))
     (seqEff (assertTrue "widened id" (eqInt widened.id 777))
     (seqEff (assertTrue "widened extra" (eqStr widened.extra "widened"))
     (seqEff (assertTrue "widened orig untouched" (eqInt e1.id 10))
     (seqEff (runRustDescriptorChecks e1 sbox)
     (log "ALL_V2_OK")))))))))))))))))
`);

    writeFileSync(join(dir, 'src/Main.rs'), `pub fn Main_eqInt(a: i64, b: i64) -> bool { a == b }
pub fn Main_addInt(a: i64, b: i64) -> i64 { (a as i32).wrapping_add(b as i32) as i64 }
pub fn Main_eqNum(a: f64, b: f64) -> bool { a == b }
pub fn Main_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn Main_divNum(a: f64, b: f64) -> f64 { a / b }
pub fn Main_negNum(a: f64) -> f64 { -a }
pub fn Main_isNaN(x: f64) -> bool { x.is_nan() }
pub fn Main_isNegZero(x: f64) -> bool { x == 0.0 && x.is_sign_negative() }
pub fn Main_isPosInf(x: f64) -> bool { x.is_infinite() && x.is_sign_positive() }
pub fn Main_isNegInf(x: f64) -> bool { x.is_infinite() && x.is_sign_negative() }
pub fn Main_eqStr(a: crate::PursString, b: crate::PursString) -> bool { a.as_str() == b.as_str() }
pub fn Main_catStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Main_assertTrue(label: crate::PursString, cond: bool) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| { assert!(cond, "assertion failed: {}", label.as_str()); purust_core::Value::Unit })))
}
pub fn Main_seqEff(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| { let _ = a.unwrap_func1()(crate::Value::Unit); b.unwrap_func1()(crate::Value::Unit) })))
}
pub fn Main_runRustDescriptorChecks(r0: crate::UnknownType, sb: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(crate::Func1::Shared(std::rc::Rc::new(move |_| {
        // Test RecordVTable descriptor operations on both boxed-field and scalar-field records:
        // borrow, set_or_widen (unique, aliased, type mismatch, new key), fields, freeze_immortal,
        // and __purust_materialize_*
        use purust_core::PurustFreeze;
        for rec in [&r0, &sb] {
            let alias = rec.clone();
            let orig_id = rec.__purust_get_field("id").unwrap().unwrap_int();
            let orig_lbl = rec.__purust_get_field("label").unwrap().unwrap_string_ref().to_owned();
            assert!(rec.__purust_get_field("score").unwrap().unwrap_number().is_sign_negative());
            // Aliased COW set_or_widen keeps alias unchanged
            let r1 = rec.clone().__purust_set_field("id", purust_core::Value::Int(456));
            assert_eq!(r1.__purust_get_field("id").unwrap().unwrap_int(), 456);
            assert_eq!(alias.__purust_get_field("id").unwrap().unwrap_int(), orig_id);
            // Type mismatch widens cleanly to DynamicRecord
            let r_widened_ty = r1.clone().__purust_set_field("id", purust_core::mk_string("not-an-int"));
            assert_eq!(r_widened_ty.__purust_get_field("id").unwrap().unwrap_string_ref(), "not-an-int");
            assert_eq!(r1.__purust_get_field("id").unwrap().unwrap_int(), 456);
            // fields() preserves label and id
            let flds = alias.__purust_record_fields().unwrap();
            assert_eq!(flds.get("id").unwrap().unwrap_int(), orig_id);
            assert_eq!(flds.get("label").unwrap().unwrap_string_ref(), orig_lbl);
            // Freeze immortal via descriptor
            alias.freeze_immortal();
            let _c = alias.clone();
        }
        // Materialize from DynamicRecord back to typed closed Record
        let dyn_rec = r0.clone().__purust_set_field("extra", purust_core::Value::Bool(true));
        let mat = dyn_rec.__purust_materialize_Record_flag_id_label_score_tag_wid();
        assert_eq!(mat.id.as_ref().unwrap().unwrap_int(), 10);
        assert!(mat.flag.as_ref().unwrap().unwrap_bool());
        let sc = mat.score.as_ref().unwrap().unwrap_number();
        assert!(sc == 0.0 && sc.is_sign_negative());
        assert_eq!(mat.label.as_ref().unwrap().unwrap_string_ref(), "a");
        purust_core::Value::Unit
    })))
}
`);

    writeFileSync(join(dir, 'spago.yaml'), `package:
  name: text-compact-test
  dependencies: []
workspace: {}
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
      runPurust(dir, args);

      const coreRs = readFileSync(join(outDir, 'purust_core/src/lib.rs'), 'utf8');
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');

      // Structural assertions on purust_core
      assert.match(coreRs, /pub struct RecordFieldDesc/, 'purust_core must define RecordFieldDesc');
      assert.match(coreRs, /static __PURUST_FIELDS_Record_flag_id_label_score_tag_wid: \[RecordFieldDesc; 6\]/, 'Record_flag_id_label_score_tag_wid must use data-driven descriptor table');
      assert.match(coreRs, /__purust_desc_materialize\(/, 'materialize must use shared __purust_desc_materialize');
      assert.match(coreRs, /#\[inline\(never\)\]\s+fn clone_heap\(&self\)/, 'Value::clone must outline clone_heap');
      assert.match(coreRs, /#\[inline\(never\)\]\s+fn drop_heap\(self\)/, 'Value::drop_fast must outline drop_heap');
      assert.match(coreRs, /pub fn __purust_map_boxed_cow[<(]/, 'purust_core must expose __purust_map_boxed_cow');
      assert.match(coreRs, /pub fn __purust_map_boxed_cow_slow\(/, 'purust_core must outline cold __purust_map_boxed_cow_slow');
      assert.match(mainRs, /__purust_map_boxed_(?:cow|borrow)\(/, 'heavy map must use non-generic __purust_map_boxed_*');
      assert.match(mainRs, /__purust_filter_any_(?:ref|owned)\(/, 'heavy filter must use non-generic __purust_filter_any_*');
      assert.match(mainRs, /__purust_boxed_slice_cow\(/, 'heavy foldl must use __purust_boxed_slice_cow');
      assert.match(mainRs, /__purust_any_boxed\(/, 'heavy any must use non-generic __purust_any_boxed');
      assert.match(mainRs, /__purust_all_boxed\(/, 'heavy all must use non-generic __purust_all_boxed');

      // Structural assertion on nested closed-record lets (no exponential 2^5 duplication)
      const nestedStart = mainRs.indexOf('pub fn Main_nestedClosedLets');
      const nestedEnd = mainRs.indexOf('\npub fn ', nestedStart + 10);
      const nestedBody = mainRs.slice(nestedStart, nestedEnd > 0 ? nestedEnd : undefined);
      assert.ok(nestedBody.length < 6000, `nestedClosedLets unexpectedly large (${nestedBody.length} chars)`);

      // Execute compiled binary and verify all assertions pass
      const run = spawnSync(bin, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, `binary failed (threaded=${threaded}):\n${run.stdout}\n${run.stderr}`);
      assert.match(run.stdout, /ALL_V2_OK/, `expected ALL_V2_OK (threaded=${threaded})`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
