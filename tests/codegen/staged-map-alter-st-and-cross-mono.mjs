// Generalized multi-type regression test (Rc + --threaded Arc) for Wave 6
// optimizer and runtime passes:
// 1. Inline SSO PursString cmp_str_fast (lengths 0..32 + UTF-8) and
//    Value::is_copy_value SSO clone/drop fast path.
// 2. Generalized Map.alter lambda lowering (non-case `\old -> Just (...)`,
//    conditional/delete lambdas) across OrdString, OrdInt, OrdNumber
//    (-0.0/+0.0/Inf), OrdTuple Int Int, and custom Ord newtype, with value
//    types Int, Number (NaN/-0.0/+Inf/-Inf), String, Boolean, Record, ADT/List,
//    and newtype, plus CoW persistence/aliasing verification.
// 3. Staged closures across ExprCase/Branch (`stageCoreFnFuncType` /
//    `stageNeutralFuncType`) preserving O(1) once-per-partial-application setup.
// 4. 2-arg `ST r t` + `STFnN` (`STArray.length`/`peek`/`poke`/`push`),
//    `STRef Int` i64 scalarization in `ST.while`, deferred `ST.for` lowering,
//    and `EffectBind` associativity + pure-bind flattening across types.
// 5. Cross-module acyclic typeclass specialization across multiple instances.
// 6. Typed record `FieldBoxedArray` fields with `any`/`all`, `length`, and
//    indexed string equality across Rc and --threaded modes.
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

test('Wave 6 general passes preserve multi-type semantics, CoW aliasing, and codegen shapes in Rc and --threaded modes', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-wave6-general-'));
  try {
    mkdirSync(join(dir, 'src/Control/Monad/ST'), { recursive: true });
    mkdirSync(join(dir, 'src/Data/Array/ST'), { recursive: true });
    mkdirSync(join(dir, 'src/Data/Map'), { recursive: true });
    mkdirSync(join(dir, 'src/Data/List'), { recursive: true });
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

    writeFileSync(join(dir, 'src/Record/Unsafe.purs'), `module Record.Unsafe (unsafeGet) where
foreign import unsafeGet :: forall r a. String -> Record r -> a
`);
    writeFileSync(join(dir, 'src/Record/Unsafe.rs'), `pub fn Record_Unsafe_unsafeGet(k: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    r.__purust_get_field(k.unwrap_string_ref()).unwrap()
}
`);

    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..), fromMaybe) where
data Maybe a = Nothing | Just a

fromMaybe :: forall a. a -> Maybe a -> a
fromMaybe d Nothing = d
fromMaybe _ (Just x) = x
`);

    writeFileSync(join(dir, 'src/Data/Tuple.purs'), `module Data.Tuple (Tuple(..), fst, snd) where
data Tuple a b = Tuple a b
fst :: forall a b. Tuple a b -> a
fst (Tuple a _) = a
snd :: forall a b. Tuple a b -> b
snd (Tuple _ b) = b
`);

    writeFileSync(join(dir, 'src/Data/Ordering.purs'), `module Data.Ordering (Ordering(..)) where
data Ordering = LT | GT | EQ
`);

    writeFileSync(join(dir, 'src/Data/Eq.purs'), `module Data.Eq (class Eq, eq, eqInt, eqString, eqNumber, eqBoolean) where

class Eq a where
  eq :: a -> a -> Boolean

foreign import eqIntImpl :: Int -> Int -> Boolean
foreign import eqStringImpl :: String -> String -> Boolean
foreign import eqNumberImpl :: Number -> Number -> Boolean
foreign import eqBooleanImpl :: Boolean -> Boolean -> Boolean

instance eqInt :: Eq Int where
  eq = eqIntImpl

instance eqString :: Eq String where
  eq = eqStringImpl

instance eqNumber :: Eq Number where
  eq = eqNumberImpl

instance eqBoolean :: Eq Boolean where
  eq = eqBooleanImpl
`);
    writeFileSync(join(dir, 'src/Data/Eq.rs'), `pub fn Data_Eq_eqIntImpl(a: i64, b: i64) -> bool { a == b }
pub fn Data_Eq_eqStringImpl(a: crate::PursString, b: crate::PursString) -> bool { a == b }
pub fn Data_Eq_eqNumberImpl(a: f64, b: f64) -> bool { a == b }
pub fn Data_Eq_eqBooleanImpl(a: bool, b: bool) -> bool { a == b }
`);

    writeFileSync(join(dir, 'src/Data/Ord.purs'), `module Data.Ord (class Ord, compare, ordInt, ordString, ordNumber, ordTuple) where

import Data.Eq (class Eq, eq)
import Data.Ordering (Ordering(..))
import Data.Tuple (Tuple(..))

class Eq a <= Ord a where
  compare :: a -> a -> Ordering

foreign import ordIntImpl :: Ordering -> Ordering -> Ordering -> Int -> Int -> Ordering
foreign import ordStringImpl :: Ordering -> Ordering -> Ordering -> String -> String -> Ordering
foreign import ordNumberImpl :: Ordering -> Ordering -> Ordering -> Number -> Number -> Ordering

instance eqTuple :: (Eq a, Eq b) => Eq (Tuple a b) where
  eq (Tuple a1 b1) (Tuple a2 b2) = if eq a1 a2 then eq b1 b2 else false

instance ordInt :: Ord Int where
  compare = ordIntImpl LT EQ GT

instance ordString :: Ord String where
  compare = ordStringImpl LT EQ GT

instance ordNumber :: Ord Number where
  compare = ordNumberImpl LT EQ GT

instance ordTuple :: (Ord a, Ord b) => Ord (Tuple a b) where
  compare (Tuple a1 b1) (Tuple a2 b2) =
    case compare a1 a2 of
      EQ -> compare b1 b2
      o -> o
`);
    writeFileSync(join(dir, 'src/Data/Ord.rs'), `pub fn Data_Ord_ordIntImpl(lt: crate::UnknownType, eq: crate::UnknownType, gt: crate::UnknownType, a: i64, b: i64) -> crate::UnknownType {
    if a < b { lt } else if a > b { gt } else { eq }
}
pub fn Data_Ord_ordStringImpl(lt: crate::UnknownType, eq: crate::UnknownType, gt: crate::UnknownType, a: crate::PursString, b: crate::PursString) -> crate::UnknownType {
    match purust_core::cmp_str_fast(a.as_str(), b.as_str()) {
        std::cmp::Ordering::Less => lt,
        std::cmp::Ordering::Equal => eq,
        std::cmp::Ordering::Greater => gt,
    }
}
pub fn Data_Ord_ordNumberImpl(lt: crate::UnknownType, eq: crate::UnknownType, gt: crate::UnknownType, a: f64, b: f64) -> crate::UnknownType {
    if a < b { lt } else if a > b { gt } else { eq }
}
`);

    writeFileSync(join(dir, 'src/Data/List/Types.purs'), `module Data.List.Types (List(..)) where
data List a = Nil | Cons a (List a)
`);

    writeFileSync(join(dir, 'src/Data/Map/Internal.purs'), `module Data.Map.Internal (Map(..), empty, insert, lookup, alter, size) where

import Data.Maybe (Maybe(..))
import Data.Ord (class Ord, compare)
import Data.Ordering (Ordering(..))

data Map k v = Leaf | Node Int Int k v (Map k v) (Map k v)

empty :: forall k v. Map k v
empty = Leaf

size :: forall k v. Map k v -> Int
size Leaf = 0
size (Node _ s _ _ _ _) = s

lookup :: forall k v. Ord k => k -> Map k v -> Maybe v
lookup _ Leaf = Nothing
lookup k (Node _ _ k' v l r) = case compare k k' of
  LT -> lookup k l
  GT -> lookup k r
  EQ -> Just v

insert :: forall k v. Ord k => k -> v -> Map k v -> Map k v
insert k v Leaf = Node 1 1 k v Leaf Leaf
insert k v (Node h s k' v' l r) = case compare k k' of
  LT -> Node h s k' v' (insert k v l) r
  GT -> Node h s k' v' l (insert k v r)
  EQ -> Node h s k v l r

alter :: forall k v. Ord k => (Maybe v -> Maybe v) -> k -> Map k v -> Map k v
alter f k m = case f (lookup k m) of
  Nothing -> m
  Just v -> insert k v m
`);

    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.purs'), `module Control.Monad.ST.Internal
  ( ST
  , Region
  , STRef
  , run
  , bind_
  , pure_
  , new
  , read
  , write
  , while
  , for
  ) where

import Data.Unit (Unit)

foreign import data Region :: Type
foreign import data ST :: Region -> Type -> Type
foreign import data STRef :: Region -> Type -> Type

foreign import run :: forall a. (forall r. ST r a) -> a
foreign import bind_ :: forall r a b. ST r a -> (a -> ST r b) -> ST r b
foreign import pure_ :: forall r a. a -> ST r a
foreign import new :: forall r a. a -> ST r (STRef r a)
foreign import read :: forall r a. STRef r a -> ST r a
foreign import write :: forall r a. a -> STRef r a -> ST r a
foreign import while :: forall r a. ST r Boolean -> ST r a -> ST r Unit
foreign import for :: forall r a. Int -> Int -> (Int -> ST r a) -> ST r Unit
`);
    writeFileSync(join(dir, 'src/Control/Monad/ST/Internal.rs'), `use std::rc::Rc;

// Suppress auto-emitted ref/modify fallback shims in minimal test stub:
// Control_Monad_ST_Internal_unwrap_cell Control_Monad_ST_Internal_modifyImpl_sv Control_Monad_ST_Internal_read_now
struct LocalStCell(perceus_ptr::CellLock<crate::UnknownType>);
fn st_action(f: impl Fn() -> crate::UnknownType + 'static) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| f())))
}
pub fn Control_Monad_ST_Internal_run(f: crate::UnknownType) -> crate::UnknownType {
    f.unwrap_func1()(crate::Value::Unit)
}
pub fn Control_Monad_ST_Internal_bind_(ma: crate::UnknownType, f: crate::UnknownType) -> crate::UnknownType {
    st_action(move || {
        let a = ma.unwrap_func1()(crate::Value::Unit);
        f.unwrap_func1()(a).unwrap_func1()(crate::Value::Unit)
    })
}
pub fn Control_Monad_ST_Internal_pure_(a: crate::UnknownType) -> crate::UnknownType {
    st_action(move || a.clone())
}
pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Class(Rc::new(LocalStCell(perceus_ptr::CellLock::new(v))))
}
pub fn Control_Monad_ST_Internal_new(v: crate::UnknownType) -> crate::UnknownType {
    st_action(move || Control_Monad_ST_Internal_new_now(v.clone()))
}
pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType {
    r.unwrap_class::<LocalStCell>().0.lock().clone()
}
pub fn Control_Monad_ST_Internal_read(r: crate::UnknownType) -> crate::UnknownType {
    st_action(move || Control_Monad_ST_Internal_read_ref_now(&r))
}
pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType {
    *r.unwrap_class::<LocalStCell>().0.lock() = v.clone();
    v
}
pub fn Control_Monad_ST_Internal_write(v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType {
    st_action(move || Control_Monad_ST_Internal_write_ref_now(v.clone(), &r))
}
pub fn Control_Monad_ST_Internal_while(cond: crate::UnknownType, body: crate::UnknownType) -> crate::UnknownType {
    st_action(move || {
        while cond.unwrap_func1()(crate::Value::Unit).unwrap_bool() {
            let _ = body.unwrap_func1()(crate::Value::Unit);
        }
        crate::Value::Unit
    })
}
pub fn Control_Monad_ST_Internal_for(lo: i64, hi: i64, f: crate::UnknownType) -> crate::UnknownType {
    st_action(move || {
        let mut i = lo;
        while i < hi {
            let _ = f.unwrap_func1()(crate::mk_int(i)).unwrap_func1()(crate::Value::Unit);
            i += 1;
        }
        crate::Value::Unit
    })
}
`);

    writeFileSync(join(dir, 'src/Control/Monad/ST/Uncurried.purs'), `module Control.Monad.ST.Uncurried
  ( STFn1
  , STFn2
  , STFn3
  , runSTFn1
  , runSTFn2
  , runSTFn3
  ) where

import Control.Monad.ST.Internal (ST)

foreign import data STFn1 :: Type -> Control.Monad.ST.Internal.Region -> Type -> Type
foreign import data STFn2 :: Type -> Type -> Control.Monad.ST.Internal.Region -> Type -> Type
foreign import data STFn3 :: Type -> Type -> Type -> Control.Monad.ST.Internal.Region -> Type -> Type

foreign import runSTFn1 :: forall a r b. STFn1 a r b -> a -> ST r b
foreign import runSTFn2 :: forall a b r c. STFn2 a b r c -> a -> b -> ST r c
foreign import runSTFn3 :: forall a b c r d. STFn3 a b c r d -> a -> b -> c -> ST r d
`);
    writeFileSync(join(dir, 'src/Control/Monad/ST/Uncurried.rs'), `pub fn Control_Monad_ST_Uncurried_runSTFn1(f: crate::UnknownType, a: crate::UnknownType) -> crate::UnknownType {
    let f = f.clone();
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| f.unwrap_func1()(a.clone()))))
}
pub fn Control_Monad_ST_Uncurried_runSTFn2(f: crate::UnknownType, a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    let f = f.clone();
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| f.unwrap_func2()(a.clone(), b.clone()))))
}
pub fn Control_Monad_ST_Uncurried_runSTFn3(f: crate::UnknownType, a: crate::UnknownType, b: crate::UnknownType, c: crate::UnknownType) -> crate::UnknownType {
    let f = f.clone();
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| f.unwrap_func3()(a.clone(), b.clone(), c.clone()))))
}
`);

    writeFileSync(join(dir, 'src/Data/Array/ST.purs'), `module Data.Array.ST
  ( STArray
  , new
  , length
  , push
  , peek
  , poke
  ) where

import Control.Monad.ST.Internal (ST)
import Control.Monad.ST.Uncurried (STFn1, STFn2, STFn3, runSTFn1, runSTFn2, runSTFn3)
import Data.Maybe (Maybe(..))

foreign import data STArray :: Control.Monad.ST.Internal.Region -> Type -> Type

foreign import new :: forall r a. ST r (STArray r a)
foreign import lengthImpl :: forall r a. STFn1 (STArray r a) r Int
foreign import pushImpl :: forall r a. STFn2 a (STArray r a) r Int
foreign import peekImpl :: forall r a. (forall b. b -> Maybe b) -> Maybe a -> Int -> STArray r a -> ST r (Maybe a)
foreign import pokeImpl :: forall r a. STFn3 Int a (STArray r a) r Boolean

length :: forall r a. STArray r a -> ST r Int
length = runSTFn1 lengthImpl

push :: forall r a. a -> STArray r a -> ST r Int
push = runSTFn2 pushImpl

peek :: forall r a. Int -> STArray r a -> ST r (Maybe a)
peek = peekImpl Just Nothing

poke :: forall r a. Int -> a -> STArray r a -> ST r Boolean
poke = runSTFn3 pokeImpl
`);
    writeFileSync(join(dir, 'src/Data/Array/ST.rs'), `use std::rc::Rc;

// Suppress auto-emitted _now shims for unused ST ops in minimal test stub:
// Data_Array_ST_sort_by_inline
struct LocalStBuf(perceus_ptr::CellLock<Vec<crate::UnknownType>>);

pub fn Data_Array_ST_new_now() -> crate::UnknownType {
    crate::Value::Class(Rc::new(LocalStBuf(perceus_ptr::CellLock::new(Vec::new()))))
}
pub fn Data_Array_ST_new() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|_| Data_Array_ST_new_now())))
}
pub fn Data_Array_ST_length_ref_now(arr: &crate::UnknownType) -> crate::UnknownType {
    crate::mk_int(arr.unwrap_class::<LocalStBuf>().0.lock().len() as i64)
}
pub fn Data_Array_ST_length_now(arr: crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_length_ref_now(&arr)
}
pub fn Data_Array_ST_lengthImpl() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|arr| Data_Array_ST_length_now(arr))))
}
pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, arr: &crate::UnknownType) -> crate::UnknownType {
    let mut g = arr.unwrap_class::<LocalStBuf>().0.lock();
    g.push(v);
    crate::mk_int(g.len() as i64)
}
pub fn Data_Array_ST_push_now(v: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_push_ref_now(v, &arr)
}
pub fn Data_Array_ST_pushImpl() -> crate::UnknownType {
    crate::Value::Func2(purust_core::Func2::Shared(Rc::new(|v, arr| Data_Array_ST_push_now(v, arr))))
}
pub fn Data_Array_ST_peek_now(idx: i64, arr: &crate::UnknownType) -> Option<crate::UnknownType> {
    let g = arr.unwrap_class::<LocalStBuf>().0.lock();
    if idx >= 0 && (idx as usize) < g.len() { Some(g[idx as usize].clone()) } else { None }
}
pub fn Data_Array_ST_peekImpl(just: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, nothing: std::rc::Rc<Purs_Data_Maybe::Maybe>, idx: i64, arr: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        match Data_Array_ST_peek_now(idx, &arr) {
            Some(v) => crate::Value::box_shared(just(v)),
            None => crate::Value::box_shared(nothing.clone()),
        }
    })))
}
pub fn Data_Array_ST_poke_ref_now(idx: i64, v: crate::UnknownType, arr: &crate::UnknownType) -> crate::UnknownType {
    let mut g = arr.unwrap_class::<LocalStBuf>().0.lock();
    if idx >= 0 && (idx as usize) < g.len() {
        g[idx as usize] = v;
        crate::mk_bool(true)
    } else {
        crate::mk_bool(false)
    }
}
pub fn Data_Array_ST_poke_now(idx: i64, v: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    Data_Array_ST_poke_ref_now(idx, v, &arr)
}
pub fn Data_Array_ST_pokeImpl() -> crate::UnknownType {
    crate::Value::Func3(purust_core::Func3::Shared(Rc::new(|idx, v, arr| Data_Array_ST_poke_now(idx.into_int(), v, arr))))
}
`);

    writeFileSync(join(dir, 'src/Data/Array.purs'), `module Data.Array (length, index, any, all) where

import Data.Maybe (Maybe(..))

foreign import length :: forall a. Array a -> Int
foreign import indexImpl :: forall a. (forall b. b -> Maybe b) -> Maybe a -> Array a -> Int -> Maybe a
foreign import any :: forall a. (a -> Boolean) -> Array a -> Boolean
foreign import all :: forall a. (a -> Boolean) -> Array a -> Boolean

index :: forall a. Array a -> Int -> Maybe a
index = indexImpl Just Nothing
`);
    writeFileSync(join(dir, 'src/Data/Array.rs'), `pub fn Data_Array_length(arr: crate::UnknownType) -> i64 {
    arr.array_len() as i64
}
pub fn Data_Array_indexImpl(just: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, nothing: std::rc::Rc<Purs_Data_Maybe::Maybe>, arr: crate::UnknownType, idx: i64) -> crate::UnknownType {
    if idx >= 0 && (idx as usize) < arr.array_len() {
        crate::Value::box_shared(just(arr.array_get(idx as usize)))
    } else {
        crate::Value::box_shared(nothing)
    }
}
pub fn Data_Array_any(p: purust_core::Func1<crate::UnknownType, bool>, arr: crate::UnknownType) -> bool {
    for el in arr.array_iter() {
        if p(el) { return true; }
    }
    false
}
pub fn Data_Array_all(p: purust_core::Func1<crate::UnknownType, bool>, arr: crate::UnknownType) -> bool {
    for el in arr.array_iter() {
        if !p(el) { return false; }
    }
    true
}
`);

    // Cross-module typeclass for monomorphization test (Deferred/Later pattern).
    // Standard instances live in ClassDef (acyclic cross-module specialization),
    // while Main also defines a downstream instance (verifying cycle safety).
    writeFileSync(join(dir, 'src/ClassDef.purs'), `module ClassDef
  ( class Combine
  , combine
  , pairCombine
  , triCombine
  ) where

foreign import addInt :: Int -> Int -> Int
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String

class Combine a where
  combine :: a -> a -> a

instance combineInt :: Combine Int where
  combine = addInt

instance combineNum :: Combine Number where
  combine = addNum

instance combineStr :: Combine String where
  combine a b = appendStr a (appendStr "|" b)

instance combineBool :: Combine Boolean where
  combine a b = if a then b else false

pairCombine :: forall a. Combine a => a -> a -> a
pairCombine x y = combine x y

triCombine :: forall a. Combine a => a -> a -> a -> a
triCombine x y z = combine (combine x y) z
`);
    writeFileSync(join(dir, 'src/ClassDef.rs'), `pub fn ClassDef_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn ClassDef_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn ClassDef_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
`);

    writeFileSync(join(dir, 'src/Main.purs'), `module Main
  ( main
  , alterAppendStrMap
  , alterIntMap
  , alterPairMap
  , alterNumMap
  , stagedMatcher
  , internTableRun
  , eachRange
  , boxedArrayChecks
  , Mode(..)
  , Tag(..)
  , Payload(..)
  ) where

import Effect (Effect)
import Data.Unit (Unit, unit)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Data.Ordering (Ordering(..))
import Data.Eq (class Eq, eq)
import Data.Ord (class Ord, compare)
import Data.List.Types (List(..))
import Data.Map.Internal as Map
import Control.Monad.ST.Internal as ST
import Data.Array.ST as STArray
import Data.Array as Array
import ClassDef (class Combine, pairCombine, triCombine)

foreign import printLine :: String -> Effect Unit
foreign import seqEff :: Effect Unit -> Effect Unit -> Effect Unit
foreign import bindEff :: forall a b. Effect a -> (a -> Effect b) -> Effect b
foreign import showInt :: Int -> String
foreign import showBool :: Boolean -> String
foreign import showNumBits :: Number -> String
foreign import addInt :: Int -> Int -> Int
foreign import subInt :: Int -> Int -> Int
foreign import ltInt :: Int -> Int -> Boolean
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String
foreign import nanVal :: Number
foreign import negZeroVal :: Number
foreign import posZeroVal :: Number
foreign import posInfVal :: Number
foreign import negInfVal :: Number
foreign import bumpSetup :: Int -> Int
foreign import readSetupCount :: Effect Int
foreign import resetSetupCount :: Effect Unit
foreign import opaqueMode :: Int -> Mode

data Mode = ModeFast | ModeAlt | ModeFallback
newtype Tag = Tag String
data Payload = PZero | PVal Int String

instance eqTag :: Eq Tag where
  eq (Tag a) (Tag b) = eq a b

instance ordTag :: Ord Tag where
  compare (Tag a) (Tag b) = compare a b

-- Downstream instance (defined in Main, which imports ClassDef) verifies
-- acyclicInstantiation does not introduce a Rust crate dependency cycle.
instance combinePayload :: Combine Payload where
  combine PZero y = y
  combine x PZero = x
  combine (PVal a sa) (PVal b sb) = PVal (addInt a b) (appendStr sa sb)

showOrd :: Ordering -> String
showOrd LT = "LT"
showOrd EQ = "EQ"
showOrd GT = "GT"

listLen :: forall a. List a -> Int
listLen xs = go 0 xs
  where
  go acc Nil = acc
  go acc (Cons _ rest) = go (addInt acc 1) rest

-- 1. SSO / cmp_str_fast across lengths 0..32 + UTF-8 multibyte
checkStrings :: String
checkStrings =
  let
    pairs =
      [ Tuple "" ""
      , Tuple "" "a"
      , Tuple "a" "b"
      , Tuple "ab" "ab"
      , Tuple "abcd" "abce"
      , Tuple "abcdefg" "abcdefh"
      , Tuple "abcdefgh" "abcdefgh"
      , Tuple "abcdefgh" "abcdefgi"
      , Tuple "abcdefgh123" "abcdefgh124"
      , Tuple "abcdefgh1234567" "abcdefgh1234568"
      , Tuple "abcdefgh12345678" "abcdefgh12345679"
      , Tuple "abcdefgh123456789" "abcdefgh123456788"
      , Tuple "0123456789abcdef0123456789abcdef" "0123456789abcdef0123456789abcdeg"
      , Tuple "caf\\x00e9" "caf\\x00ea"
      , Tuple "a\\x00e9b" "a\\x00e9b"
      ]
    go acc idx = case Array.index pairs idx of
      Nothing -> acc
      Just (Tuple a b) ->
        let tag = showOrd (compare a b)
            eqStr = if eq a b then "1" else "0"
        in go (appendStr acc (appendStr tag (appendStr eqStr ","))) (addInt idx 1)
  in go "" 0

-- 2. Generalized Map.alter lambdas (non-case \`\\old -> Just (...)\` & conditional/delete)
alterAppendStrMap :: String -> Int -> Map.Map String (List Int) -> Map.Map String (List Int)
alterAppendStrMap k x m = Map.alter (\\old -> Just (Cons x (fromMaybe Nil old))) k m

alterIntMap :: Int -> Int -> Map.Map Int Int -> Map.Map Int Int
alterIntMap k delta m = Map.alter (\\old ->
  let next = addInt (fromMaybe 0 old) delta
  in if eq next 0 then Nothing else Just next
) k m

alterPairMap :: Tuple Int Int -> String -> Map.Map (Tuple Int Int) String -> Map.Map (Tuple Int Int) String
alterPairMap k s m = Map.alter (\\old -> Just (appendStr (fromMaybe "" old) s)) k m

alterNumMap :: Number -> Number -> Map.Map Number Number -> Map.Map Number Number
alterNumMap k v m = Map.alter (\\old -> Just (addNum (fromMaybe 0.0 old) v)) k m

alterTagMap :: Tag -> Payload -> Map.Map Tag Payload -> Map.Map Tag Payload
alterTagMap k p m = Map.alter (\\old -> case old of
  Nothing -> Just p
  Just (PVal n s) -> Just (PVal (addInt n 1) s)
  Just PZero -> Just p
) k m

checkMaps :: String
checkMaps =
  let
    m0 = Map.empty
    m1 = alterAppendStrMap "k1234567890" 10 (alterAppendStrMap "short" 1 (alterAppendStrMap "long-heap-key-beyond-sso-16" 5 m0))
    -- Keep m1 alive (aliasing / CoW persistence check) while altering into m2
    m2 = alterAppendStrMap "k1234567890" 20 (alterAppendStrMap "caf\\x00e9" 7 m1)
    l1 = maybeListLen (Map.lookup "k1234567890" m1)
    l2 = maybeListLen (Map.lookup "k1234567890" m2)
    l3 = maybeListLen (Map.lookup "caf\\x00e9" m1)
    l4 = maybeListLen (Map.lookup "caf\\x00e9" m2)

    i0 = alterIntMap 3 10 (alterIntMap 1 5 Map.empty)
    i1 = alterIntMap 1 (subInt 0 5) (alterIntMap 3 7 i0)
    iv0 = fromMaybe (-1) (Map.lookup 1 i0)
    iv1 = fromMaybe (-1) (Map.lookup 1 i1)
    iv3 = fromMaybe (-1) (Map.lookup 3 i1)

    p0 = alterPairMap (Tuple 2 9) "a" Map.empty
    p1 = alterPairMap (Tuple 2 9) "b" p0
    pv0 = fromMaybe "-" (Map.lookup (Tuple 2 9) p0)
    pv1 = fromMaybe "-" (Map.lookup (Tuple 2 9) p1)

    n0 = alterNumMap posZeroVal negZeroVal (alterNumMap posInfVal nanVal (alterNumMap negInfVal posInfVal Map.empty))
    nv0 = showNumBits (fromMaybe 99.0 (Map.lookup posZeroVal n0))
    nvInf = showNumBits (fromMaybe 99.0 (Map.lookup posInfVal n0))

    t0 = alterTagMap (Tag "alpha") (PVal 4 "ok") Map.empty
    t1 = alterTagMap (Tag "alpha") PZero t0
    tv = case Map.lookup (Tag "alpha") t1 of
      Just (PVal n s) -> appendStr (showInt n) (appendStr ":" s)
      _ -> "bad"
  in
    appendStr (showInt l1) (appendStr "," (
    appendStr (showInt l2) (appendStr "," (
    appendStr (showInt l3) (appendStr "," (
    appendStr (showInt l4) (appendStr "|" (
    appendStr (showInt iv0) (appendStr "," (
    appendStr (showInt iv1) (appendStr "," (
    appendStr (showInt iv3) (appendStr "|" (
    appendStr pv0 (appendStr "," (
    appendStr pv1 (appendStr "|" (
    appendStr nv0 (appendStr "," (
    appendStr nvInf (appendStr "|" tv)))))))))))))))))))))
  where
  maybeListLen Nothing = 0
  maybeListLen (Just xs) = listLen xs

-- 3. Staged closure across ExprCase / Branch: O(1) setup must run ONCE per partial application.
stagedMatcher :: Mode -> Int -> Int -> Boolean
stagedMatcher mode seed = case mode of
  ModeFast ->
    let base = bumpSetup seed
    in \\x -> eq (addInt base x) 100
  ModeAlt ->
    let base = bumpSetup (addInt seed 1)
    in \\x -> ltInt x base
  ModeFallback ->
    let base = bumpSetup (addInt seed 2)
    in \\x -> eq x base

checkStagedPrint :: Effect Unit
checkStagedPrint =
  bindEff resetSetupCount \\_ ->
  let
    fnA = stagedMatcher (opaqueMode 0) 90
    -- Call fnA 5 times; bumpSetup must have been called only ONCE!
    h1 = if fnA 10 then 1 else 0
    h2 = if fnA 11 then 1 else 0
    h3 = if fnA 10 then 1 else 0
    h4 = if fnA 9 then 1 else 0
    h5 = if fnA 10 then 1 else 0
    sumA = addInt (addInt (addInt h1 h2) (addInt h3 h4)) h5
  in
    bindEff readSetupCount \\cAfterA ->
    let
      fnB = stagedMatcher (opaqueMode 1) 5
      h6 = if fnB 4 then 1 else 0
      h7 = if fnB 9 then 1 else 0
      sumAll = addInt sumA (addInt h6 h7)
    in
      bindEff readSetupCount \\cAfterB ->
      printLine (appendStr "staged=" (
        appendStr (showInt sumAll) (appendStr ":" (
        appendStr (showInt cAfterA) (appendStr ":" (showInt cAfterB))))))


-- 4. 2-arg ST r t + STFnN + STRef Int scalarization + deferred ST.for + EffectBind associativity
eachRange :: forall r. Int -> (Int -> ST.ST r Unit) -> ST.ST r Unit
eachRange n f = ST.for 0 n f

type TableRes =
  { count :: Int
  , found :: Int
  , total :: Number
  , tag :: Tag
  , ok :: Boolean
  }

internTableRun :: Int -> TableRes
internTableRun n = ST.run (
  ST.bind_ STArray.new \\arr ->
  ST.bind_ (
    ST.bind_ (ST.pure_ 10) \\base ->
    ST.bind_ (eachRange n \\i -> ST.bind_ (STArray.push (addInt base i) arr) \\_ -> ST.pure_ unit) \\_ ->
    ST.pure_ base
  ) \\baseVal ->
  ST.bind_ (ST.new 0) \\idxRef ->
  ST.bind_ (ST.new (-1)) \\foundRef ->
  ST.bind_ (ST.while (ST.bind_ (ST.read foundRef) \\f -> ST.pure_ (ltInt f 0)) (
    ST.bind_ (ST.read idxRef) \\idx ->
    ST.bind_ (STArray.length arr) \\len ->
    if ltInt idx len then
      ST.bind_ (STArray.peek idx arr) \\mb ->
      let v = fromMaybe 0 mb
      in if eq v (addInt baseVal (subInt n 1)) then
        ST.bind_ (ST.write idx foundRef) \\_ -> ST.pure_ unit
      else
        ST.bind_ (ST.write (addInt idx 1) idxRef) \\_ -> ST.pure_ unit
    else
      ST.bind_ (ST.write len foundRef) \\_ -> ST.pure_ unit
  )) \\_ ->
  ST.bind_ (STArray.length arr) \\finalLen ->
  ST.bind_ (ST.read foundRef) \\finalFound ->
  ST.bind_ (STArray.poke 0 777 arr) \\okPoke ->
  ST.bind_ (STArray.peek 0 arr) \\p0 ->
  let is777 = case p0 of
        Just 777 -> true
        _ -> false
  in ST.pure_
    { count: finalLen
    , found: finalFound
    , total: addNum posZeroVal negZeroVal
    , tag: Tag (if is777 then "hit" else "miss")
    , ok: okPoke
    }
)

checkST :: String
checkST =
  let
    r = internTableRun 8
    Tag tg = r.tag
  in
    appendStr (showInt r.count) (appendStr "," (
    appendStr (showInt r.found) (appendStr "," (
    appendStr (showNumBits r.total) (appendStr "," (
    appendStr tg (appendStr "," (showBool r.ok))))))))

-- 5. Cross-module acyclic typeclass specialization + downstream cycle safety
checkCrossMod :: String
checkCrossMod =
  let
    ci = triCombine 10 20 30
    cn = pairCombine 1.5 (-0.25)
    cs = triCombine "a" "bb" "ccc"
    cb = pairCombine true false
    cp = case pairCombine (PVal 3 "x") (PVal 4 "y") of
      PVal n s -> appendStr (showInt n) s
      PZero -> "0"
  in
    appendStr (showInt ci) (appendStr "," (
    appendStr (showNumBits cn) (appendStr "," (
    appendStr cs (appendStr "," (
    appendStr (showBool cb) (appendStr "," cp)))))))

-- 6. FieldBoxedArray records (Array String, Array Payload, empty [], excluded Array Int)
type BoxRec =
  { names :: Array String
  , payloads :: Array Payload
  , nums :: Array Int
  }

boxedArrayChecks :: BoxRec -> String
boxedArrayChecks rec =
  let
    nLen = Array.length rec.names
    pLen = Array.length rec.payloads
    iLen = Array.length rec.nums
    hasTarget = Array.any (\\s -> eq s "needle") rec.names
    allNonEmpty = Array.all (\\s -> if eq s "" then false else true) rec.names
    idxEq = case Array.index rec.names 1 of
      Just s -> eq s "needle"
      Nothing -> false
    hasPVal = Array.any (\\p -> case p of
      PVal n _ -> eq n 42
      PZero -> false
    ) rec.payloads
  in
    appendStr (showInt nLen) (appendStr "," (
    appendStr (showInt pLen) (appendStr "," (
    appendStr (showInt iLen) (appendStr "," (
    appendStr (showBool hasTarget) (appendStr "," (
    appendStr (showBool allNonEmpty) (appendStr "," (
    appendStr (showBool idxEq) (appendStr "," (showBool hasPVal))))))))))))

-- 7. Multi-step nested ADT constructor borrow (AppBorrowArgs E0716 lifetime regression)
data WrapOp a = WOp1 Int a | WOp2 Int a a
data ExprNode = ELeaf Int | EWrap (WrapOp ExprNode)

evalExprNode :: Int -> ExprNode -> Int
evalExprNode limit root = go limit root
  where
  go acc node = case node of
    ELeaf n -> addInt acc n
    EWrap (WOp1 k sub) ->
      let next = go acc sub
      in if ltInt next 0 then -1 else addInt next k
    EWrap (WOp2 k l r) ->
      let lRes = go acc l
      in if ltInt lRes 0 then -1 else addInt (go lRes r) k

checkNestedBorrow :: String
checkNestedBorrow =
  let
    tree = EWrap (WOp2 5 (EWrap (WOp1 3 (ELeaf 10))) (EWrap (WOp2 2 (ELeaf 4) (ELeaf 6))))
  in showInt (evalExprNode 0 tree)

main :: Effect Unit
main =
  seqEff (printLine (appendStr "str=" checkStrings)) (
  seqEff (printLine (appendStr "map=" checkMaps)) (
  seqEff checkStagedPrint (
  seqEff (printLine (appendStr "st=" checkST)) (
  seqEff (printLine (appendStr "xmod=" checkCrossMod)) (
  seqEff (printLine (appendStr "barr1=" (boxedArrayChecks { names: [ "head", "needle", "tail" ], payloads: [ PZero, PVal 42 "x" ], nums: [ 1, 2, 3 ] }))) (
  seqEff (printLine (appendStr "barr0=" (boxedArrayChecks { names: [], payloads: [], nums: [] })))
         (printLine (appendStr "nb=" checkNestedBorrow))))))))
`);
    writeFileSync(join(dir, 'src/Main.rs'), `use std::rc::Rc;
use std::sync::atomic::{AtomicI64, Ordering};

static SETUP_COUNT: AtomicI64 = AtomicI64::new(0);

pub fn Main_bumpSetup(seed: i64) -> i64 {
    SETUP_COUNT.fetch_add(1, Ordering::SeqCst);
    seed
}
pub fn Main_readSetupCount() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|_| crate::mk_int(SETUP_COUNT.load(Ordering::SeqCst)))))
}
pub fn Main_resetSetupCount() -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(|_| { SETUP_COUNT.swap(0, Ordering::SeqCst); crate::Value::Unit })))
}
pub fn Main_opaqueMode(i: i64) -> crate::Mode {
    match i {
        0 => crate::Mode::ModeFast,
        1 => crate::Mode::ModeAlt,
        _ => crate::Mode::ModeFallback,
    }
}
pub fn Main_bindEff(ma: crate::UnknownType, f: purust_core::Func1<crate::UnknownType, crate::UnknownType>) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        let a = ma.unwrap_func1()(crate::Value::Unit);
        f(a).unwrap_func1()(crate::Value::Unit)
    })))
}
pub fn Main_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn Main_subInt(a: i64, b: i64) -> i64 { a.wrapping_sub(b) }
pub fn Main_ltInt(a: i64, b: i64) -> bool { a < b }
pub fn Main_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn Main_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn Main_showInt(a: i64) -> crate::PursString { crate::PursString::from(a.to_string()) }
pub fn Main_showBool(b: bool) -> crate::PursString { crate::PursString::from(if b { "true" } else { "false" }) }
pub fn Main_showNumBits(a: f64) -> crate::PursString {
    if a.is_nan() { crate::PursString::from("NaN") }
    else if a.is_infinite() { crate::PursString::from(if a.is_sign_negative() { "-Inf" } else { "+Inf" }) }
    else if a == 0.0 { crate::PursString::from(if a.is_sign_negative() { "-0.0" } else { "+0.0" }) }
    else { crate::PursString::from(format!("{}", a)) }
}
pub fn Main_nanVal() -> f64 { f64::NAN }
pub fn Main_negZeroVal() -> f64 { -0.0_f64 }
pub fn Main_posZeroVal() -> f64 { 0.0_f64 }
pub fn Main_posInfVal() -> f64 { f64::INFINITY }
pub fn Main_negInfVal() -> f64 { f64::NEG_INFINITY }
pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| { println!("{}", s.as_str()); crate::Value::Unit })))
}
pub fn Main_seqEff(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        let _ = a.unwrap_func1()(crate::Value::Unit);
        b.unwrap_func1()(crate::Value::Unit)
    })))
}
`);

    for (const threaded of [false, true]) {
      const mode = threaded ? 'threaded' : 'rc';
      const outDir = join(dir, `out-${mode}`);
      const binPath = join(dir, `app-${mode}`);
      const args = [
        ...(threaded ? ['--threaded'] : []),
        '--sources', join(dir, 'src/**/*.purs'),
        '--out', outDir,
        '--main', 'Main',
        '--bin', binPath,
      ];
      const buildRes = spawnSync(launcher, args, {
        encoding: 'utf8',
        env: { ...process.env, PURUST_JS: '1' },
      });
      assert.equal(buildRes.status, 0, `${mode} build failed:\n${buildRes.stdout}\n${buildRes.stderr}`);

      const runRes = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(runRes.status, 0, `${mode} run failed:\n${runRes.stdout}\n${runRes.stderr}`);

      const expected = [
        'str=EQ1,LT0,LT0,EQ1,LT0,LT0,EQ1,LT0,LT0,LT0,LT0,GT0,LT0,LT0,EQ1,',
        'map=1,2,0,1|5,-1,17|a,ab|+0.0,NaN|5:ok',
        'staged=4:1:2',
        'st=8,7,+0.0,hit,true',
        'xmod=60,1.25,a|bb|ccc,false,7xy',
        'barr1=3,2,3,true,true,true,true',
        'barr0=0,0,0,false,true,false,false',
        'nb=30',
      ].join('\n');
      assert.equal(runRes.stdout.trim(), expected, `${mode} output mismatch`);

      // Structural codegen assertions:
      const mainRs = readFileSync(join(outDir, 'Purs_Main/src/lib.rs'), 'utf8');
      const sliceFn = (src, name) => {
        const idx = src.indexOf(`pub fn ${name}`);
        assert.ok(idx >= 0, `${mode}: missing pub fn ${name}`);
        const next = src.indexOf('\npub fn ', idx + name.length + 7);
        return next >= 0 ? src.slice(idx, next) : src.slice(idx);
      };

      // Generalized Map.alter lowers without Func1::Shared boxing.
      const alterStrBody = sliceFn(mainRs, 'Main_alterAppendStrMap');
      assert.ok(alterStrBody.includes('__purust_map_alter_opt_str'), `${mode}: expected __purust_map_alter_opt_str in Main_alterAppendStrMap:\n${alterStrBody}`);
      assert.ok(!alterStrBody.includes('Func1::Shared'), `${mode}: unexpected Func1::Shared in Main_alterAppendStrMap:\n${alterStrBody}`);

      const alterIntBody = sliceFn(mainRs, 'Main_alterIntMap');
      assert.ok(alterIntBody.includes('__purust_map_alter_in_place_int'), `${mode}: expected __purust_map_alter_in_place_int in Main_alterIntMap:\n${alterIntBody}`);
      assert.ok(!alterIntBody.includes('Func1::Shared'), `${mode}: unexpected Func1::Shared in Main_alterIntMap:\n${alterIntBody}`);

      const alterPairBody = sliceFn(mainRs, 'Main_alterPairMap');
      assert.ok(alterPairBody.includes('__purust_map_alter_in_place_pair'), `${mode}: expected __purust_map_alter_in_place_pair in Main_alterPairMap:\n${alterPairBody}`);

      const alterNumBody = sliceFn(mainRs, 'Main_alterNumMap');
      assert.ok(alterNumBody.includes('__purust_map_alter_opt_key_by'), `${mode}: expected __purust_map_alter_opt_key_by in Main_alterNumMap:\n${alterNumBody}`);

      // ST.while + STRef Int scalarization + zero mk_typed_func_lazy in internTableRun.
      const internBody = sliceFn(mainRs, 'Main_internTableRun');
      assert.ok(internBody.includes('__purust_lref_'), `${mode}: expected scalarized __purust_lref_ in Main_internTableRun:\n${internBody}`);
      assert.ok(!internBody.includes('mk_typed_func_lazy'), `${mode}: unexpected mk_typed_func_lazy in Main_internTableRun:\n${internBody}`);

      // Staged closure across ExprCase/Branch must stay 2-arg returning Func1 (not over-eta-expanded to 3 args).
      const stagedBody = sliceFn(mainRs, 'Main_stagedMatcher');
      assert.ok(stagedBody.includes('-> purust_core::Func1<'), `${mode}: expected Main_stagedMatcher to return Func1 (staged at arity 2):\n${stagedBody}`);

      // Cross-module typeclass specialization in ClassDef.
      const classDefRs = readFileSync(join(outDir, 'Purs_ClassDef/src/lib.rs'), 'utf8');
      assert.ok(/pub fn ClassDef_triCombine__[A-Za-z0-9_]+/.test(classDefRs), `${mode}: expected cross-module monomorphized ClassDef_triCombine__* in Purs_ClassDef:\n${classDefRs}`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('cross-module monomorphization invalidates cached defining modules across incremental edits (add, type-change, no-op, remove)', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-cross-mono-cache-'));
  try {
    mkdirSync(join(dir, 'src'), { recursive: true });
    writeFileSync(join(dir, 'src/ClassDef.purs'), `module ClassDef where

foreign import addInt :: Int -> Int -> Int
foreign import addNum :: Number -> Number -> Number
foreign import appendStr :: String -> String -> String
foreign import subOne :: Int -> Int
foreign import isPos :: Int -> Boolean

class Comb a where
  comb :: a -> a -> a

instance combInt :: Comb Int where
  comb = addInt

instance combNum :: Comb Number where
  comb = addNum

instance combStr :: Comb String where
  comb = appendStr

combineTwice :: forall a. Comb a => a -> a -> a
combineTwice x y = go 2 x
  where
  go n acc = if isPos n then go (subOne n) (comb acc y) else acc
`);
    writeFileSync(join(dir, 'src/ClassDef.rs'), `
pub fn ClassDef_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn ClassDef_addNum(a: f64, b: f64) -> f64 { a + b }
pub fn ClassDef_appendStr(a: crate::PursString, b: crate::PursString) -> crate::PursString {
    crate::PursString::from(format!("{}{}", a.as_str(), b.as_str()))
}
pub fn ClassDef_subOne(n: i64) -> i64 { n.wrapping_sub(1) }
pub fn ClassDef_isPos(n: i64) -> bool { n > 0 }
`);
    writeFileSync(join(dir, 'src/Main.rs'), `
pub fn Main_showInt(a: i64) -> crate::PursString { crate::PursString::from(a.to_string()) }
pub fn Main_showNumBits(a: f64) -> crate::PursString {
    if a.is_nan() { crate::PursString::from("NaN") }
    else if a == 0.0 && a.is_sign_negative() { crate::PursString::from("-0.0") }
    else { crate::PursString::from(format!("{}", a)) }
}
pub fn Main_negZero() -> f64 { -0.0_f64 }
pub fn Main_printLine(s: crate::PursString) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| { println!("{}", s.as_str()); crate::Value::Unit })))
}
`);

    const outDir = join(dir, 'output/purust_output');
    const binPath = join(dir, 'app');
    const runBuild = () => {
      const res = spawnSync(launcher, [
        '--sources', join(dir, 'src/**/*.purs'),
        '--output', join(dir, 'output'),
        '--main', 'Main',
        '--bin', binPath,
      ], { encoding: 'utf8', env: { ...process.env, PURUST_JS: '1' } });
      assert.equal(res.status, 0, `build failed:\n${res.stdout}\n${res.stderr}`);
      const run = spawnSync(binPath, [], { encoding: 'utf8' });
      assert.equal(run.status, 0, `run failed:\n${run.stdout}\n${run.stderr}`);
      return run.stdout.trim();
    };
    const classDefPath = join(outDir, 'Purs_ClassDef/src/lib.rs');

    // Step 1: Warm cache without any cross-module specialization of ClassDef.combineTwice.
    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import ClassDef (addInt)
foreign import data Effect :: Type -> Type
foreign import showInt :: Int -> String
foreign import printLine :: String -> Effect Unit
main :: Effect Unit
main = printLine (showInt (addInt 1 2))
`);
    assert.equal(runBuild(), '3');
    assert.doesNotMatch(readFileSync(classDefPath, 'utf8'), /ClassDef_combineTwice__/);

    // Step 2: Edit Main to add an Int cross-module specialization; ClassDef must invalidate and emit it.
    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import ClassDef (combineTwice)
foreign import data Effect :: Type -> Type
foreign import showInt :: Int -> String
foreign import printLine :: String -> Effect Unit
main :: Effect Unit
main = printLine (showInt (combineTwice 10 5))
`);
    assert.equal(runBuild(), '20');
    const rsStep2 = readFileSync(classDefPath, 'utf8');
    assert.match(rsStep2, /pub fn ClassDef_combineTwice__[A-Za-z0-9_]+/);

    // Step 3: Edit Main to switch instantiation types (String + Number -0.0); ClassDef must update.
    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import ClassDef (appendStr, combineTwice)
foreign import data Effect :: Type -> Type
foreign import showNumBits :: Number -> String
foreign import negZero :: Number
foreign import printLine :: String -> Effect Unit
main :: Effect Unit
main = printLine (appendStr (combineTwice "a" "b") (appendStr "|" (showNumBits (combineTwice negZero negZero))))
`);
    assert.equal(runBuild(), 'abb|-0.0');
    const rsStep3 = readFileSync(classDefPath, 'utf8');
    assert.match(rsStep3, /pub fn ClassDef_combineTwice__[A-Za-z0-9_]+/);
    assert.notEqual(rsStep3, rsStep2, 'ClassDef must re-emit when cross-module instantiation types change');

    // Step 4: No-op rebuild must hit cache and preserve Purs_ClassDef/src/lib.rs mtime.
    const mtimeBefore = statSync(classDefPath).mtimeMs;
    assert.equal(runBuild(), 'abb|-0.0');
    assert.equal(statSync(classDefPath).mtimeMs, mtimeBefore, 'no-op rebuild must preserve ClassDef mtime');

    // Step 5: Edit Main to remove cross-module specialization; ClassDef must drop stale specialized fn.
    writeFileSync(join(dir, 'src/Main.purs'), `module Main where
import ClassDef (addInt)
foreign import data Effect :: Type -> Type
foreign import showInt :: Int -> String
foreign import printLine :: String -> Effect Unit
main :: Effect Unit
main = printLine (showInt (addInt 4 5))
`);
    assert.equal(runBuild(), '9');
    assert.doesNotMatch(readFileSync(classDefPath, 'utf8'), /ClassDef_combineTwice__/);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
