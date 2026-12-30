// Multi-type regression test for unboxed `pub enum` constructor fields:
// - `Option<T>` for `Maybe T` (scalars, IEEE-754 Number, Char, Unit, ValueEnum,
//   16B PursString with NonZeroU8 niche, null-pointer-niche ADT & boxed Record_*,
//   inline Copy Record_*, nested Maybe (Maybe a), polymorphic Maybe a, newtypes)
// - Direct inline Copy `Record_*` and `PerceusPtr<Record_*>` fields (with dynamic
//   fallback materialization and COW updates)
// - Direct `Option<PerceusPtr<Vec<Value>>>` for boxed arrays while preserving
//   primitive `Array Int` / `Array Number` representations
// - Size-monotonicity guard (wide `Option` skipped when it would grow a small enum),
//   FFI exclusion guard, cross-module construction/matching, first-class constructors,
//   Perceus in-place reuse (unique + aliased), and module-level CAF `PurustFreeze`
//   across Release (Rc), --dev, and --threaded (Arc + PerceusPtr).
import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../../', import.meta.url));
const launcher = join(root, 'bin/purust');

function writeFixture(dir) {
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

  writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..), fromMaybe) where

data Maybe a = Nothing | Just a

fromMaybe :: forall a. a -> Maybe a -> a
fromMaybe d m = case m of
  Nothing -> d
  Just x -> x
`);

  writeFileSync(join(dir, 'src/Types.purs'), `module Types
  ( Color(..)
  , Leaf(..)
  , UserId(..)
  , Label(..)
  , Point
  , BigRec
  , TokLike(..)
  , RichNode(..)
  , BoxNum(..)
  , BoxStr(..)
  , PolyBox(..)
  , SmallEnum(..)
  , FfiEnum(..)
  , FfiUnqualEnum(..)
  , describeTok
  , describeRich
  , bumpRich
  , unwrapBoxNum
  , unwrapBoxStr
  , unwrapPoly
  , describeSmall
  , cafTok
  , cafRich
  ) where

import Data.Maybe (Maybe(..))
import Data.Unit (Unit, unit)

foreign import intToStr :: Int -> String
foreign import numToStr :: Number -> String
foreign import boolToStr :: Boolean -> String
foreign import charToStr :: Char -> String
foreign import concatStr :: String -> String -> String
foreign import addInt :: Int -> Int -> Int
foreign import lteInt :: Int -> Int -> Boolean
foreign import isNegZero :: Number -> Boolean
foreign import isNanNum :: Number -> Boolean
foreign import arrLen :: forall a. Array a -> Int
foreign import arrHeadOr :: forall a. a -> Array a -> a
foreign import sumIntArr :: Array Int -> Int
foreign import sumNumArr :: Array Number -> Number

data Color = Red | Green | Blue

data Leaf = Leaf Int String

newtype UserId = UserId Int
newtype Label = Label String

type Point = { x :: Int, y :: Int }

type BigRec =
  { title :: String
  , count :: Int
  , score :: Number
  , tag :: Color
  }

-- Multi-variant enum whose widest sibling is (String, String) = 32B:
-- Option<PursString> (16B via NonZeroU8 niche) + PursString (16B) = 32B <= 32B.
data TokLike
  = TokEmpty
  | TokPair String String
  | TokQual (Maybe Label) String
  | TokNum (Maybe Number)
  | TokFlag (Maybe Boolean) (Maybe Char) (Maybe Unit) (Maybe Color)

-- Multi-variant enum exercising direct Record_*, Maybe Record_*, Maybe Adt,
-- nested Maybe (Maybe Int), boxed Array, and primitive Array Int / Array Number.
data RichNode
  = NodeInline Point (Maybe Point)
  | NodeBoxed BigRec (Maybe BigRec)
  | NodeLeaf (Maybe Leaf) (Maybe UserId)
  | NodeNested (Maybe (Maybe Int))
  | NodeArrays (Array Leaf) (Array String) (Array Int) (Array Number)

-- Single-constructor enums: wide Option<f64> / Option<PursString> allowed.
data BoxNum = BoxNum (Maybe Number)
data BoxStr = BoxStr (Maybe String)

-- Polymorphic Maybe field.
data PolyBox a = PolyBox (Maybe a)

-- Small multi-variant enum: sibling is 1B bool, so wide Maybe Int must stay
-- boxed as Rc/PerceusPtr<Maybe> to satisfy size-monotonicity.
data SmallEnum
  = SmallMaybe (Maybe Int)
  | SmallFlag Boolean

-- Enum explicitly referenced in FFI must stay completely untouched.
data FfiEnum
  = FfiWrap (Maybe Leaf) BigRec

-- Enum referenced unqualified in an importer's FFI must also stay untouched.
data FfiUnqualEnum
  = FfiUnqualWrap (Array Leaf)

colorStr :: Color -> String
colorStr c = case c of
  Red -> "R"
  Green -> "G"
  Blue -> "B"

leafStr :: Leaf -> String
leafStr (Leaf n s) = concatStr (intToStr n) (concatStr ":" s)

bigStr :: BigRec -> String
bigStr r =
  concatStr r.title
    (concatStr "/"
      (concatStr (intToStr r.count)
        (concatStr "/"
          (concatStr (numToStr r.score)
            (concatStr "/" (colorStr r.tag))))))

describeTok :: TokLike -> String
describeTok t = case t of
  TokEmpty -> "empty"
  TokPair a b -> concatStr a (concatStr "::" b)
  TokQual Nothing n -> concatStr "_." n
  TokQual (Just (Label m)) n -> concatStr m (concatStr "." n)
  TokNum Nothing -> "num:none"
  TokNum (Just v) ->
    if isNegZero v then "num:-0.0"
    else if isNanNum v then "num:NaN"
    else concatStr "num:" (numToStr v)
  TokFlag mb mc mu mcol ->
    let
      sb = case mb of
        Nothing -> "-"
        Just b -> boolToStr b
      sc = case mc of
        Nothing -> "-"
        Just c -> charToStr c
      su = case mu of
        Nothing -> "-"
        Just _ -> "()"
      sk = case mcol of
        Nothing -> "-"
        Just k -> colorStr k
    in concatStr sb (concatStr "," (concatStr sc (concatStr "," (concatStr su (concatStr "," sk)))))

describeRich :: RichNode -> String
describeRich n = case n of
  NodeInline p mp ->
    let
      base = concatStr (intToStr p.x) (concatStr "," (intToStr p.y))
      extra = case mp of
        Nothing -> "none"
        Just q -> concatStr (intToStr q.x) (concatStr "," (intToStr q.y))
    in concatStr "inl:" (concatStr base (concatStr "|" extra))
  NodeBoxed r mr ->
    let
      extra = case mr of
        Nothing -> "none"
        Just r2 -> bigStr r2
    in concatStr "box:" (concatStr (bigStr r) (concatStr "|" extra))
  NodeLeaf ml mid ->
    let
      sl = case ml of
        Nothing -> "none"
        Just l -> leafStr l
      si = case mid of
        Nothing -> "none"
        Just (UserId k) -> intToStr k
    in concatStr "leaf:" (concatStr sl (concatStr "|" si))
  NodeNested mm -> case mm of
    Nothing -> "nest:N"
    Just Nothing -> "nest:JN"
    Just (Just k) -> concatStr "nest:JJ:" (intToStr k)
  NodeArrays ls ss is ns ->
    let
      hLeaf = leafStr (arrHeadOr (Leaf 0 "z") ls)
      hStr = arrHeadOr "z" ss
    in concatStr "arr:"
      (concatStr (intToStr (arrLen ls))
        (concatStr ":"
          (concatStr hLeaf
            (concatStr "|"
              (concatStr (intToStr (arrLen ss))
                (concatStr ":"
                  (concatStr hStr
                    (concatStr "|"
                      (concatStr (intToStr (sumIntArr is))
                        (concatStr "|" (numToStr (sumNumArr ns))))))))))))

bumpRich :: Int -> RichNode -> RichNode
bumpRich steps node =
  if lteInt steps 0 then node
  else case node of
    NodeBoxed r mr ->
      let nextR = r { count = addInt r.count 1 }
      in bumpRich (addInt steps (-1)) (NodeBoxed nextR mr)
    NodeInline p mp ->
      let nextP = p { x = addInt p.x 1 }
      in bumpRich (addInt steps (-1)) (NodeInline nextP mp)
    other -> other

unwrapBoxNum :: BoxNum -> String
unwrapBoxNum (BoxNum mn) = case mn of
  Nothing -> "bn:none"
  Just v ->
    if isNegZero v then "bn:-0.0"
    else if isNanNum v then "bn:NaN"
    else concatStr "bn:" (numToStr v)

unwrapBoxStr :: BoxStr -> String
unwrapBoxStr (BoxStr ms) = case ms of
  Nothing -> "bs:none"
  Just s -> concatStr "bs:" s

unwrapPoly :: forall a. (a -> String) -> PolyBox a -> String
unwrapPoly f (PolyBox ma) = case ma of
  Nothing -> "poly:none"
  Just x -> concatStr "poly:" (f x)

describeSmall :: SmallEnum -> String
describeSmall s = case s of
  SmallMaybe Nothing -> "sm:none"
  SmallMaybe (Just k) -> concatStr "sm:" (intToStr k)
  SmallFlag b -> concatStr "sf:" (boolToStr b)

cafTok :: TokLike
cafTok = TokQual (Just (Label "Data.LongModuleName.Path")) "identifierLongEnough"

cafRich :: RichNode
cafRich = NodeBoxed
  { title: "caf-title-long-string", count: 7, score: 2.5, tag: Green }
  (Just { title: "caf-opt", count: 9, score: 0.5, tag: Blue })
`);

  writeFileSync(join(dir, 'src/Types.rs'), `pub fn intToStr(n: i64) -> String { n.to_string() }
pub fn numToStr(n: f64) -> String {
    if n.is_nan() { "NaN".to_string() }
    else if n.is_infinite() { if n.is_sign_negative() { "-Infinity".to_string() } else { "Infinity".to_string() } }
    else { format!("{}", n) }
}
pub fn boolToStr(b: bool) -> String { if b { "true".to_string() } else { "false".to_string() } }
pub fn charToStr(c: char) -> String { c.to_string() }
pub fn concatStr(a: &str, b: &str) -> String {
    let mut s = String::with_capacity(a.len() + b.len());
    s.push_str(a);
    s.push_str(b);
    s
}
pub fn addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn lteInt(a: i64, b: i64) -> bool { a <= b }
pub fn isNegZero(n: f64) -> bool { n == 0.0 && n.is_sign_negative() }
pub fn isNanNum(n: f64) -> bool { n.is_nan() }
pub fn arrLen(arr: crate::UnknownType) -> i64 { arr.array_len() as i64 }
pub fn arrHeadOr(def: crate::UnknownType, arr: crate::UnknownType) -> crate::UnknownType {
    if arr.array_len() == 0 { def } else { arr.unwrap_array()[0].clone() }
}
pub fn sumIntArr(arr: crate::UnknownType) -> i64 {
    match arr.resolve() {
        purust_core::Value::IntArray(v) => v.iter().copied().sum(),
        purust_core::Value::Int32Array(v) => v.iter().map(|&x| x as i64).sum(),
        purust_core::Value::EmptyArray => 0,
        _ => arr.unwrap_array().iter().map(|x| x.unwrap_int()).sum(),
    }
}
pub fn sumNumArr(arr: crate::UnknownType) -> f64 {
    match arr.resolve() {
        purust_core::Value::NumberArray(v) => v.iter().copied().sum(),
        purust_core::Value::EmptyArray => 0.0,
        _ => arr.unwrap_array().iter().map(|x| x.unwrap_number()).sum(),
    }
}
`);

  writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Effect (Effect)
import Data.Unit (Unit, unit)
import Data.Maybe (Maybe(..))
import Types
  ( Color(..)
  , Leaf(..)
  , UserId(..)
  , Label(..)
  , Point
  , BigRec
  , TokLike(..)
  , RichNode(..)
  , BoxNum(..)
  , BoxStr(..)
  , PolyBox(..)
  , SmallEnum(..)
  , FfiEnum(..)
  , FfiUnqualEnum(..)
  , describeTok
  , describeRich
  , bumpRich
  , unwrapBoxNum
  , unwrapBoxStr
  , unwrapPoly
  , describeSmall
  , cafTok
  , cafRich
  )

foreign import printLine :: String -> Effect Unit
foreign import concatStr :: String -> String -> String
foreign import intToStr :: Int -> String
foreign import negZero :: Number
foreign import nanVal :: Number
foreign import posInf :: Number
foreign import negInf :: Number
foreign import mkDynBigRec :: forall a. String -> Int -> Number -> a
foreign import touchFfiEnum :: FfiEnum -> String
foreign import touchFfiUnqual :: FfiUnqualEnum -> Int

apply1 :: forall a b. (a -> b) -> a -> b
apply1 f x = f x

apply2 :: forall a b c. (a -> b -> c) -> a -> b -> c
apply2 f x y = f x y

crossMatchTok :: TokLike -> String
crossMatchTok t = case t of
  TokQual Nothing s -> concatStr "xnone:" s
  TokQual (Just (Label m)) s -> concatStr "xjust:" (concatStr m (concatStr "/" s))
  other -> describeTok other

crossMatchBoxed :: RichNode -> String
crossMatchBoxed n = case n of
  NodeBoxed r (Just r2) -> concatStr r.title (concatStr "+" (concatStr r2.title (concatStr ":" (intToStr r.count))))
  NodeBoxed r Nothing -> concatStr r.title (concatStr ":none:" (intToStr r.count))
  other -> describeRich other

joinBar :: String -> String -> String
joinBar a b = concatStr a (concatStr "|" b)

joinNl :: String -> String -> String
joinNl a b = concatStr a (concatStr "\\n" b)

main :: Effect Unit
main =
  let
    p0 :: Point
    p0 = { x: 3, y: 4 }
    p1 :: Point
    p1 = { x: -7, y: 9 }
    br0 :: BigRec
    br0 = { title: "alpha", count: 10, score: 1.25, tag: Red }
    brDyn :: BigRec
    brDyn = mkDynBigRec "dyn-rec" 42 3.5

    -- First-class constructor applications
    fcQual = apply2 TokQual (Just (Label "Mod")) "fn"
    fcBox = apply2 NodeBoxed br0 (Just brDyn)

    -- Unique + aliased Perceus reuse
    sharedNode = NodeBoxed br0 Nothing
    bumpedUnique = bumpRich 5 (NodeBoxed { title: "uniq", count: 1, score: 0.0, tag: Blue } Nothing)
    bumpedAliased = bumpRich 4 sharedNode
    bumpedInline = bumpRich 3 (NodeInline p0 (Just p1))

    -- IEEE-754 edge cases in Maybe Number
    nLine = joinBar (describeTok (TokNum Nothing))
      (joinBar (describeTok (TokNum (Just negZero)))
        (joinBar (describeTok (TokNum (Just nanVal)))
          (joinBar (describeTok (TokNum (Just posInf)))
            (joinBar (describeTok (TokNum (Just negInf)))
              (unwrapBoxNum (BoxNum (Just negZero)))))))

    -- Strings (empty, ASCII inline, non-ASCII UTF-8 inline, heap > 15B)
    sLine = joinBar (describeTok (TokQual Nothing "bare"))
      (joinBar (describeTok (TokQual (Just (Label "")) "e"))
        (joinBar (describeTok (TokQual (Just (Label "éλ🎉")) "u"))
          (joinBar (crossMatchTok cafTok)
            (joinBar (unwrapBoxStr (BoxStr Nothing))
              (unwrapBoxStr (BoxStr (Just "heap-string-over-fifteen-bytes")))))))

    -- Small scalar Maybes + ValueEnum
    fLine = joinBar (describeTok (TokFlag Nothing Nothing Nothing Nothing))
      (joinBar (describeTok (TokFlag (Just false) (Just 'λ') (Just unit) (Just Green)))
        (describeTok (TokFlag (Just true) (Just '★') (Just unit) (Just Blue))))

    -- Nested Maybe (Maybe Int) + polymorphic PolyBox
    mLine = joinBar (describeRich (NodeNested Nothing))
      (joinBar (describeRich (NodeNested (Just Nothing)))
        (joinBar (describeRich (NodeNested (Just (Just 0))))
          (joinBar (describeRich (NodeNested (Just (Just 99))))
            (joinBar (unwrapPoly intToStr (PolyBox (Just 12)))
              (joinBar (unwrapPoly (\\s -> s) (PolyBox (Just "ok")))
                (unwrapPoly (\\_ -> "x") (PolyBox Nothing)))))))

    -- Direct Record_*, DynamicRecord materialization, Leaf + newtype UserId
    rLine = joinBar (describeRich (NodeInline p0 Nothing))
      (joinBar (describeRich bumpedInline)
        (joinBar (crossMatchBoxed fcBox)
          (joinBar (crossMatchBoxed sharedNode)
            (joinBar (crossMatchBoxed bumpedAliased)
              (joinBar (crossMatchBoxed bumpedUnique)
                (describeRich cafRich))))))

    lLine = joinBar (describeRich (NodeLeaf Nothing Nothing))
      (joinBar (describeRich (NodeLeaf (Just (Leaf 7 "hi")) (Just (UserId 88))))
        (joinBar (describeRich (NodeArrays [] [] [] []))
          (describeRich (NodeArrays [ Leaf 1 "a", Leaf 2 "b" ] [ "s1", "s2" ] [ 10, 20, 30 ] [ 1.5, 2.5 ]))))

    gLine = joinBar (describeSmall (SmallMaybe Nothing))
      (joinBar (describeSmall (SmallMaybe (Just 55)))
        (joinBar (describeSmall (SmallFlag true))
          (joinBar (crossMatchTok fcQual)
            (joinBar (touchFfiEnum (apply1 (FfiWrap (Just (Leaf 9 "f"))) br0))
              (intToStr (touchFfiUnqual (FfiUnqualWrap [ Leaf 1 "x", Leaf 2 "y" ])))))))
  in
    printLine
      (joinNl nLine (joinNl sLine (joinNl fLine (joinNl mLine (joinNl rLine (joinNl lLine gLine))))))
`);

  writeFileSync(join(dir, 'src/Main.rs'), `pub fn printLine(s: &str) { println!("{}", s); }
pub fn concatStr(a: &str, b: &str) -> String { format!("{}{}", a, b) }
pub fn intToStr(n: i64) -> String { n.to_string() }
pub fn negZero() -> f64 { -0.0 }
pub fn nanVal() -> f64 { f64::NAN }
pub fn posInf() -> f64 { f64::INFINITY }
pub fn negInf() -> f64 { f64::NEG_INFINITY }
pub fn mkDynBigRec(title: &str, count: i64, score: f64) -> crate::UnknownType {
    let mut fields = purust_core::RecordFields::new();
    fields.insert("title".to_owned(), purust_core::Value::SharedString(purust_core::PursString::from_str_slice(title)));
    fields.insert("count".to_owned(), purust_core::Value::Int(count));
    fields.insert("score".to_owned(), purust_core::Value::Number(score));
    fields.insert("tag".to_owned(), Purs_Types::Color::Blue.__purust_box());
    purust_core::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(fields))
}
pub fn touchFfiEnum(v: std::rc::Rc<Purs_Types::FfiEnum>) -> String {
    match v.as_ref() {
        Purs_Types::FfiEnum::FfiWrap(ml, rec) => {
            let t = rec.__purust_get_field("title").unwrap().unwrap_string();
            let has_leaf = matches!(ml.as_ref(), Purs_Data_Maybe::Maybe::Just(_));
            format!("ffi:{}:{}", t, has_leaf)
        }
    }
}
pub fn touchFfiUnqual(v: crate::UnknownType) -> i64 {
    use super::FfiUnqualEnum;
    match v.unwrap_class::<FfiUnqualEnum>() {
        FfiUnqualEnum::FfiUnqualWrap(arr) => arr.array_len() as i64,
    }
}
`);
}

test('unboxed enum fields (Option<T>, inline/boxed Record_*, boxed Array) across Release, --dev, and --threaded', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-enum-unboxed-fields-'));
  try {
    writeFixture(dir);
    const expected = [
      'num:none|num:-0.0|num:NaN|num:Infinity|num:-Infinity|bn:-0.0',
      '_.bare|.e|éλ🎉.u|xjust:Data.LongModuleName.Path/identifierLongEnough|bs:none|bs:heap-string-over-fifteen-bytes',
      '-,-,-,-|false,λ,(),G|true,★,(),B',
      'nest:N|nest:JN|nest:JJ:0|nest:JJ:99|poly:12|poly:ok|poly:none',
      'inl:3,4|none|inl:6,4|-7,9|alpha+dyn-rec:10|alpha:none:10|alpha:none:14|uniq:none:6|box:caf-title-long-string/7/2.5/G|caf-opt/9/0.5/B',
      'leaf:none|none|leaf:7:hi|88|arr:0:0:z|0:z|0|0|arr:2:1:a|2:s1|60|4',
      'sm:none|sm:55|sf:true|xjust:Mod/fn|ffi:alpha:true|2',
    ].join('\n');

    const variants = [
      { name: 'release', extraFlags: [], threaded: false, dev: false },
      { name: 'dev', extraFlags: ['--dev'], threaded: false, dev: true },
      { name: 'threaded-release', extraFlags: ['--threaded'], threaded: true, dev: false },
    ];

    for (const v of variants) {
      const outDir = join(dir, `out-${v.name}`);
      const binPath = join(dir, `bin-${v.name}`);
      const build = spawnSync(
        launcher,
        [
          '--main', 'Main',
          '--no-daemon',
          '--no-cache',
          '--sources', 'src/**/*.purs',
          '--output', outDir,
          '-o', binPath,
          ...v.extraFlags,
        ],
        {
          cwd: dir,
          encoding: 'utf8',
          timeout: 240000,
          env: { ...process.env, CARGO_BUILD_JOBS: '2', RAYON_NUM_THREADS: '2' },
        }
      );
      assert.equal(
        build.status,
        0,
        `[${v.name}] build failed:\nSTDOUT:\n${build.stdout}\nSTDERR:\n${build.stderr}`
      );

      const typesRs = readFileSync(join(outDir, 'purust_output/Purs_Types/src/lib.rs'), 'utf8');
      if (!v.dev) {
        const ptrPrefix = v.threaded ? 'perceus_ptr::PerceusPtr' : 'std::rc::Rc';
        assert.match(
          typesRs,
          /TokQual\(std::option::Option<purust_core::PursString>, purust_core::PursString\)/,
          `[${v.name}] TokQual must unbox Maybe Label to Option<PursString>`
        );
        assert.match(
          typesRs,
          /TokNum\(std::option::Option<f64>\)/,
          `[${v.name}] TokNum must unbox Maybe Number to Option<f64> (fits in 32B TokPair budget)`
        );
        assert.match(
          typesRs,
          /TokFlag\(std::option::Option<bool>, std::option::Option<char>, std::option::Option<\(\)>, std::option::Option<crate::Color>\)/,
          `[${v.name}] TokFlag must unbox narrow scalar/ValueEnum Maybes`
        );
        assert.match(
          typesRs,
          /NodeInline\(purust_core::Record_x_y, std::option::Option<purust_core::Record_x_y>\)/,
          `[${v.name}] NodeInline must unbox Point and Maybe Point inline`
        );
        assert.match(
          typesRs,
          /NodeBoxed\(perceus_ptr::PerceusPtr<purust_core::Record_count_score_tag_title>, std::option::Option<perceus_ptr::PerceusPtr<purust_core::Record_count_score_tag_title>>\)/,
          `[${v.name}] NodeBoxed must store direct PerceusPtr<Record_*> and Option<PerceusPtr<Record_*>>`
        );
        assert.match(
          typesRs,
          new RegExp(`NodeLeaf\\(std::option::Option<${ptrPrefix}::<crate::Leaf>>|NodeLeaf\\(std::option::Option<${ptrPrefix}<crate::Leaf>>`),
          `[${v.name}] NodeLeaf must unbox Maybe Leaf via null-pointer niche`
        );
        assert.match(
          typesRs,
          /NodeArrays\(std::option::Option<perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>>, std::option::Option<perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>>, crate::UnknownType, crate::UnknownType\)/,
          `[${v.name}] NodeArrays must unbox boxed arrays while preserving primitive Int/Number arrays`
        );
        assert.match(
          typesRs,
          /BoxNum\(std::option::Option<f64>\)/,
          `[${v.name}] single-ctor BoxNum must unbox Option<f64>`
        );
        assert.match(
          typesRs,
          /BoxStr\(std::option::Option<purust_core::PursString>\)/,
          `[${v.name}] single-ctor BoxStr must unbox Option<PursString>`
        );
        assert.match(
          typesRs,
          new RegExp(`SmallMaybe\\(${ptrPrefix}<Purs_Data_Maybe::Maybe>\\)`),
          `[${v.name}] SmallEnum must NOT widen for Maybe Int (size-monotonicity guard)`
        );
        assert.match(
          typesRs,
          new RegExp(`FfiWrap\\(${ptrPrefix}<Purs_Data_Maybe::Maybe>, crate::UnknownType\\)`),
          `[${v.name}] FfiEnum referenced in FFI must stay boxed`
        );
        assert.match(
          typesRs,
          /FfiUnqualWrap\(crate::UnknownType\)/,
          `[${v.name}] FfiUnqualEnum referenced unqualified in importer FFI must stay boxed`
        );
      }

      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `[${v.name}] binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trimEnd(), expected, `[${v.name}] output mismatch`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

test('unboxed enum Maybe fields in derived/local Eq borrowChain and __aborrow TCO (Release, --dev, --threaded)', () => {
  const dir = mkdtempSync(join(tmpdir(), 'purust-enum-unboxed-rec-borrow-'));
  try {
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
    writeFileSync(join(dir, 'src/Data/Eq.purs'), `module Data.Eq (class Eq, eq) where
class Eq a where
  eq :: a -> a -> Boolean
instance eqInt :: Eq Int where
  eq = eqIntImpl
instance eqString :: Eq String where
  eq = eqStringImpl
foreign import eqIntImpl :: Int -> Int -> Boolean
foreign import eqStringImpl :: String -> String -> Boolean
`);
    writeFileSync(join(dir, 'src/Data/Eq.rs'), `pub fn eqIntImpl(a: i32, b: i32) -> bool { a == b }
pub fn eqStringImpl(a: &str, b: &str) -> bool { a == b }
`);
    writeFileSync(join(dir, 'src/Data/HeytingAlgebra.purs'), `module Data.HeytingAlgebra (class HeytingAlgebra, conj, disj, (&&), (||)) where
class HeytingAlgebra a where
  conj :: a -> a -> a
  disj :: a -> a -> a
infixr 3 conj as &&
infixr 2 disj as ||
instance heytingAlgebraBoolean :: HeytingAlgebra Boolean where
  conj = boolConj
  disj = boolDisj
foreign import boolConj :: Boolean -> Boolean -> Boolean
foreign import boolDisj :: Boolean -> Boolean -> Boolean
`);
    writeFileSync(join(dir, 'src/Data/HeytingAlgebra.rs'), `pub fn Data_HeytingAlgebra_boolConj(a: bool, b: bool) -> bool { a && b }
pub fn Data_HeytingAlgebra_boolDisj(a: bool, b: bool) -> bool { a || b }
`);
    writeFileSync(join(dir, 'src/Data/Maybe.purs'), `module Data.Maybe (Maybe(..)) where
data Maybe a = Nothing | Just a
`);
    writeFileSync(join(dir, 'src/Data/Tuple.purs'), `module Data.Tuple (Tuple(..)) where
data Tuple a b = Tuple a b
`);
    writeFileSync(join(dir, 'src/ArrHelpers.purs'), `module ArrHelpers (arrLen, arrAt, anyArr, allZipArr) where

import Data.HeytingAlgebra ((&&), (||))

foreign import arrLen :: forall a. Array a -> Int
foreign import arrAt :: forall a. Int -> Array a -> a
foreign import addInt :: Int -> Int -> Int
foreign import ltInt :: Int -> Int -> Boolean
foreign import eqInt :: Int -> Int -> Boolean

anyArr :: forall a. (a -> Boolean) -> Array a -> Boolean
anyArr p xs = go 0 (arrLen xs)
  where
  go i n = if ltInt i n then p (arrAt i xs) || go (addInt i 1) n else false

allZipArr :: forall a. (a -> a -> Boolean) -> Array a -> Array a -> Boolean
allZipArr p xs ys = eqInt (arrLen xs) (arrLen ys) && go 0 (arrLen xs)
  where
  go i n = if ltInt i n then p (arrAt i xs) (arrAt i ys) && go (addInt i 1) n else true
`);
    writeFileSync(join(dir, 'src/ArrHelpers.rs'), `pub fn ArrHelpers_arrLen(arr: crate::UnknownType) -> i64 { arr.array_len() as i64 }
pub fn ArrHelpers_arrAt(i: i64, arr: crate::UnknownType) -> crate::UnknownType { arr.array_get(i as usize) }
pub fn ArrHelpers_addInt(a: i64, b: i64) -> i64 { a.wrapping_add(b) }
pub fn ArrHelpers_ltInt(a: i64, b: i64) -> bool { a < b }
pub fn ArrHelpers_eqInt(a: i64, b: i64) -> bool { a == b }
`);
    writeFileSync(join(dir, 'src/RecTypes.purs'), `module RecTypes (RecTy(..), hasFlag, eqRecTy) where

import ArrHelpers (allZipArr, anyArr)
import Data.Eq (class Eq, eq)
import Data.HeytingAlgebra ((&&), (||))
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

data RecTy
  = RFlag
  | RAtom String Int
  | RPair RecTy RecTy
  | RRow (Array (Tuple String RecTy)) (Maybe RecTy)
  | RBranch (Maybe (Tuple RecTy RecTy))

instance eqRecTyInst :: Eq RecTy where
  eq = eqRecTy

eqRecTy :: RecTy -> RecTy -> Boolean
eqRecTy a b = case a, b of
  RFlag, RFlag -> true
  RAtom s1 n1, RAtom s2 n2 -> eq s1 s2 && eq n1 n2
  RPair l1 r1, RPair l2 r2 -> eq l1 l2 && eq r1 r2
  RRow fs1 Nothing, RRow fs2 Nothing ->
    allZipArr (\\(Tuple k1 t1) (Tuple k2 t2) -> eq k1 k2 && eq t1 t2) fs1 fs2
  RRow fs1 (Just tl1), RRow fs2 (Just tl2) ->
    allZipArr (\\(Tuple k1 t1) (Tuple k2 t2) -> eq k1 k2 && eq t1 t2) fs1 fs2 && eq tl1 tl2
  RBranch Nothing, RBranch Nothing -> true
  RBranch (Just (Tuple l1 r1)), RBranch (Just (Tuple l2 r2)) -> eq l1 l2 && eq r1 r2
  _, _ -> false

-- Tree recursion with a tail self-call descending through Maybe RecTy (Option<PerceusPtr<RecTy>>)
-- and Maybe (Tuple RecTy RecTy) (Option<PerceusPtr<Tuple>>), triggering __aborrow<'__pa> TCO.
hasFlag :: RecTy -> Boolean
hasFlag = case _ of
  RFlag -> true
  RAtom _ _ -> false
  RPair a b -> hasFlag a || hasFlag b
  RRow fs mTl ->
    anyArr (\\(Tuple _ t) -> hasFlag t) fs
      || case mTl of
        Nothing -> false
        Just tl -> hasFlag tl
  RBranch mPair ->
    case mPair of
      Nothing -> false
      Just (Tuple l r) -> hasFlag l || hasFlag r
`);
    writeFileSync(join(dir, 'src/Main.purs'), `module Main (main) where

import Data.Eq (eq)
import Data.HeytingAlgebra ((&&))
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Data.Unit (Unit)
import RecTypes (RecTy(..), hasFlag)

foreign import printBools :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Effect Unit

main :: Effect Unit
main =
  let
    t1 = RRow [ Tuple "a" (RAtom "x" 1) ] (Just (RRow [ Tuple "b" (RAtom "y" 2) ] (Just RFlag)))
    t2 = RRow [ Tuple "a" (RAtom "x" 1) ] (Just (RRow [ Tuple "b" (RAtom "y" 2) ] (Just RFlag)))
    t3 = RRow [ Tuple "a" (RAtom "x" 1) ] (Just (RRow [ Tuple "b" (RAtom "z" 2) ] Nothing))
    b1 = RBranch (Just (Tuple (RAtom "k" 3) t1))
    b2 = RBranch (Just (Tuple (RAtom "k" 3) t2))
    b3 = RBranch (Just (Tuple (RAtom "k" 3) t3))
  in
    printBools (eq t1 t2) (eq t1 t3) (hasFlag t1) (hasFlag t3) (eq b1 b2) (hasFlag b1 && (if hasFlag b3 then false else true))
`);
    writeFileSync(join(dir, 'src/Main.rs'), `pub fn printBools(a: bool, b: bool, c: bool, d: bool, e: bool, f: bool) {
    println!("{},{},{},{},{},{}", a, b, c, d, e, f);
}
`);

    const variants = [
      { name: 'release', extraFlags: [], dev: false },
      { name: 'dev', extraFlags: ['--dev'], dev: true },
      { name: 'threaded-release', extraFlags: ['--threaded'], dev: false },
    ];
    for (const v of variants) {
      const outDir = join(dir, `out-${v.name}`);
      const binPath = join(dir, `bin-${v.name}`);
      const build = spawnSync(
        launcher,
        [
          '--main', 'Main',
          '--no-daemon',
          '--no-cache',
          '--sources', 'src/**/*.purs',
          '--output', outDir,
          '-o', binPath,
          ...v.extraFlags,
        ],
        {
          cwd: dir,
          encoding: 'utf8',
          timeout: 240000,
          env: { ...process.env, CARGO_BUILD_JOBS: '2', RAYON_NUM_THREADS: '2' },
        }
      );
      assert.equal(
        build.status,
        0,
        `[${v.name}] build failed:\nSTDOUT:\n${build.stdout}\nSTDERR:\n${build.stderr}`
      );
      if (!v.dev) {
        const recRs = readFileSync(join(outDir, 'purust_output/Purs_RecTypes/src/lib.rs'), 'utf8');
        assert.match(recRs, /RRow\(std::option::Option<perceus_ptr::PerceusPtr<Vec<crate::UnknownType>>>, std::option::Option</, `[${v.name}] RRow fields should be unboxed`);
        assert.match(recRs, /RecTypes_hasFlag__aborrow/, `[${v.name}] hasFlag should emit __aborrow TCO companion`);
      }
      const run = spawnSync(binPath, [], { cwd: dir, encoding: 'utf8', timeout: 30000 });
      assert.equal(run.status, 0, `[${v.name}] binary failed:\n${run.stderr}`);
      assert.equal(run.stdout.trimEnd(), 'true,false,true,false,true,true', `[${v.name}] output mismatch`);
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
