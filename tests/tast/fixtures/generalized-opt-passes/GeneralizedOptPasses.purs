module GeneralizedOptPasses where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (infinity, isNaN, nan)
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

-- 1. Generalized double-buffered worklist tuple pass:
--    (String, Int), (Int, Int), (Number, Boolean), (Char, String)

wlStrInt :: Array (Tuple String Int) -> Int
wlStrInt initQ = go 0 initQ
  where
  go acc queue =
    if Array.length queue == 0 then acc
    else
      let
        step = Array.foldl
          (\st (Tuple s n) ->
            let acc' = st.acc + SCU.length s + n
            in if n > 1
               then { acc: acc', next: Array.snoc st.next (Tuple (s <> "!") (n - 1)) }
               else { acc: acc', next: st.next }
          )
          { acc, next: [] }
          queue
      in
        go step.acc step.next

wlIntInt :: Array (Tuple Int Int) -> Int
wlIntInt initQ = go 0 initQ
  where
  go acc queue =
    if Array.length queue == 0 then acc
    else
      let
        step = Array.foldl
          (\st (Tuple a b) ->
            let acc' = st.acc + a * 3 + b
            in if b > 0
               then { acc: acc', next: Array.snoc st.next (Tuple (a + 2) (b - 1)) }
               else { acc: acc', next: st.next }
          )
          { acc, next: [] }
          queue
      in
        go step.acc step.next

wlNumBool :: Array (Tuple Number Boolean) -> String
wlNumBool initQ = go 0.0 0 0 initQ
  where
  go numAcc nanCnt infCnt queue =
    if Array.length queue == 0 then
      show numAcc <> ":" <> show nanCnt <> ":" <> show infCnt
    else
      let
        step = Array.foldl
          (\st (Tuple x flag) ->
            if isNaN x then
              { numAcc: st.numAcc, nanCnt: st.nanCnt + 1, infCnt: st.infCnt, next: st.next }
            else if x == infinity || x == negate infinity then
              { numAcc: st.numAcc, nanCnt: st.nanCnt, infCnt: st.infCnt + 1, next: st.next }
            else
              let delta = if flag then x else negate x
                  numAcc' = st.numAcc + delta
              in if flag && x > 0.25
                 then { numAcc: numAcc', nanCnt: st.nanCnt, infCnt: st.infCnt, next: Array.snoc st.next (Tuple (x * 0.5) false) }
                 else { numAcc: numAcc', nanCnt: st.nanCnt, infCnt: st.infCnt, next: st.next }
          )
          { numAcc, nanCnt, infCnt, next: [] }
          queue
      in
        go step.numAcc step.nanCnt step.infCnt step.next

wlCharStr :: Array (Tuple Char String) -> String
wlCharStr initQ = go 0 "" initQ
  where
  go codeAcc strAcc queue =
    if Array.length queue == 0 then show codeAcc <> ":" <> strAcc
    else
      let
        step = Array.foldl
          (\st (Tuple ch s) ->
            let cAcc' = st.cAcc + toCharCode ch
                sAcc' = st.sAcc <> s
            in if SCU.length s > 1
               then { cAcc: cAcc', sAcc: sAcc', next: Array.snoc st.next (Tuple 'z' (SCU.drop 1 s)) }
               else { cAcc: cAcc', sAcc: sAcc', next: st.next }
          )
          { cAcc: codeAcc, sAcc: strAcc, next: [] }
          queue
      in
        go step.cAcc step.sAcc step.next

-- 2. Generalized ScopedEnvMap pass:
--    Keys: String & Int; Values: Int, Number (with NaN/-0.0/Inf), Boolean, Char, Record

data ScopeTree
  = Leaf Int String
  | WithBind Int String Int ScopeTree ScopeTree
  | Deep Int ScopeTree

evalStrInt :: Map String Int -> ScopeTree -> Int
evalStrInt env = case _ of
  Leaf _ k -> fromMaybe (-1) (Map.lookup k env) + (if Map.member k env then 100 else 0)
  WithBind _ k v l r ->
    let env' = Map.insert k v env
    in evalStrInt env' l + evalStrInt env r
  Deep n body ->
    if n <= 0 then evalStrInt env body
    else evalStrInt (Map.insert ("d_" <> show n) (n * 10) env) (Deep (n - 1) body)

evalStrNum :: Map String Number -> ScopeTree -> Number
evalStrNum env = case _ of
  Leaf _ k -> fromMaybe 0.0 (Map.lookup k env)
  WithBind _ k v l r ->
    let env' = Map.insert k (if v == 0 then (-0.0) else if v == 99 then nan else if v == 88 then infinity else 0.5 * toNum v) env
        lv = evalStrNum env' l
        rv = evalStrNum env r
    in if isNaN lv then 1000.0 + rv else lv + rv
  Deep n body ->
    if n <= 0 then evalStrNum env body
    else evalStrNum (Map.insert ("d_" <> show n) (0.25 * toNum n) env) (Deep (n - 1) body)

toNum :: Int -> Number
toNum n = case n of
  0 -> 0.0
  1 -> 1.0
  2 -> 2.0
  3 -> 3.0
  4 -> 4.0
  5 -> 5.0
  _ -> 10.0

evalStrBool :: Map String Boolean -> ScopeTree -> Int
evalStrBool env = case _ of
  Leaf _ k -> case Map.lookup k env of
    Just true -> 11
    Just false -> 3
    Nothing -> 0
  WithBind _ k v l r ->
    evalStrBool (Map.insert k (v `mod` 2 == 0) env) l + evalStrBool env r
  Deep n body ->
    if n <= 0 then evalStrBool env body
    else evalStrBool (Map.insert ("d_" <> show n) (n `mod` 2 == 0) env) (Deep (n - 1) body)

evalStrChar :: Map String Char -> ScopeTree -> Int
evalStrChar env = case _ of
  Leaf _ k -> maybeCharCode (Map.lookup k env)
  WithBind _ k v l r ->
    let ch = if v == 1 then 'A' else if v == 2 then 'é' else 'Z'
    in evalStrChar (Map.insert k ch env) l + evalStrChar env r
  Deep n body ->
    if n <= 0 then evalStrChar env body
    else evalStrChar (Map.insert ("d_" <> show n) 'x' env) (Deep (n - 1) body)

maybeCharCode :: Maybe Char -> Int
maybeCharCode = case _ of
  Just c -> toCharCode c
  Nothing -> -1

type BoxRec = { label :: String, weight :: Int }

evalStrRec :: Map String BoxRec -> ScopeTree -> Int
evalStrRec env = case _ of
  Leaf _ k -> case Map.lookup k env of
    Just r -> SCU.length r.label * 10 + r.weight
    Nothing -> -1
  WithBind _ k v l r ->
    evalStrRec (Map.insert k { label: k <> "_sh", weight: v } env) l + evalStrRec env r
  Deep n body ->
    if n <= 0 then evalStrRec env body
    else evalStrRec (Map.insert ("d_" <> show n) { label: "deep", weight: n } env) (Deep (n - 1) body)

evalIntInt :: Map Int Int -> ScopeTree -> Int
evalIntInt env = case _ of
  Leaf k _ -> fromMaybe (-1) (Map.lookup k env) + (if Map.member k env then 100 else 0)
  WithBind k _ v l r ->
    evalIntInt (Map.insert k v env) l + evalIntInt env r
  Deep n body ->
    if n <= 0 then evalIntInt env body
    else evalIntInt (Map.insert (1000 + n) (n * 7) env) (Deep (n - 1) body)

evalIntNum :: Map Int Number -> ScopeTree -> Number
evalIntNum env = case _ of
  Leaf k _ -> fromMaybe 0.0 (Map.lookup k env)
  WithBind k _ v l r ->
    let env' = Map.insert k (if v == 99 then nan else if v == 0 then (-0.0) else 0.5 * toNum v) env
        lv = evalIntNum env' l
        rv = evalIntNum env r
    in if isNaN lv then 2000.0 + rv else lv + rv
  Deep n body ->
    if n <= 0 then evalIntNum env body
    else evalIntNum (Map.insert (1000 + n) (0.5 * toNum n) env) (Deep (n - 1) body)

evalIntBool :: Map Int Boolean -> ScopeTree -> Int
evalIntBool env = case _ of
  Leaf k _ -> case Map.lookup k env of
    Just true -> 17
    Just false -> 5
    Nothing -> 0
  WithBind k _ v l r ->
    evalIntBool (Map.insert k (v `mod` 2 == 0) env) l + evalIntBool env r
  Deep n body ->
    if n <= 0 then evalIntBool env body
    else evalIntBool (Map.insert (1000 + n) (n `mod` 2 == 0) env) (Deep (n - 1) body)

evalIntChar :: Map Int Char -> ScopeTree -> Int
evalIntChar env = case _ of
  Leaf k _ -> maybeCharCode (Map.lookup k env)
  WithBind k _ v l r ->
    let ch = if v == 1 then 'B' else if v == 2 then 'é' else 'Y'
    in evalIntChar (Map.insert k ch env) l + evalIntChar env r
  Deep n body ->
    if n <= 0 then evalIntChar env body
    else evalIntChar (Map.insert (1000 + n) 'q' env) (Deep (n - 1) body)

evalIntRec :: Map Int BoxRec -> ScopeTree -> Int
evalIntRec env = case _ of
  Leaf k _ -> case Map.lookup k env of
    Just r -> SCU.length r.label * 10 + r.weight
    Nothing -> -1
  WithBind k _ v l r ->
    evalIntRec (Map.insert k { label: "int_" <> show k, weight: v } env) l + evalIntRec env r
  Deep n body ->
    if n <= 0 then evalIntRec env body
    else evalIntRec (Map.insert (1000 + n) { label: "d", weight: n } env) (Deep (n - 1) body)

-- 3. Generalized Map.values fold HashMap + sortWith tie-breaking across
--    Int, String, (Int, Int), (Int, String), (String, Int), and Number fallback

type Entry = { rank :: Int, score :: Int }

foldSortIntMap :: Array { k :: Int, r :: Int, s :: Int, del :: Boolean } -> Int
foldSortIntMap xs =
  let
    mp = Array.foldl
      (\m x ->
        if x.del then Map.delete x.k m
        else case Map.lookup x.k m of
          Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
          Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    sorted = Array.sortWith _.rank (Array.fromFoldable mp)
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 sorted

foldSortStrMap :: Array { k :: String, r :: Int, s :: Int, del :: Boolean } -> Int
foldSortStrMap xs =
  let
    mp = Array.foldl
      (\m x ->
        if x.del then Map.delete x.k m
        else case Map.lookup x.k m of
          Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
          Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    sorted = Array.sortWith _.rank (Array.fromFoldable mp)
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 sorted

foldSortPairIntIntMap :: Array { k :: Tuple Int Int, r :: Int, s :: Int } -> Int
foldSortPairIntIntMap xs =
  let
    mp = Array.foldl
      (\m x -> case Map.lookup x.k m of
        Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
        Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    sorted = Array.sortWith _.rank (Array.fromFoldable mp)
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 sorted

foldSortPairIntStrMap :: Array { k :: Tuple Int String, r :: Int, s :: Int, del :: Boolean } -> Int
foldSortPairIntStrMap xs =
  let
    mp = Array.foldl
      (\m x ->
        if x.del then Map.delete x.k m
        else case Map.lookup x.k m of
          Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
          Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    sorted = Array.sortWith _.rank (Array.fromFoldable mp)
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 sorted

foldSortPairStrIntMap :: Array { k :: Tuple String Int, r :: Int, s :: Int } -> Int
foldSortPairStrIntMap xs =
  let
    mp = Array.foldl
      (\m x -> case Map.lookup x.k m of
        Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
        Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    vals = Array.fromFoldable mp
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 vals

foldSortNumMapFallback :: Array { k :: Number, r :: Int, s :: Int } -> Int
foldSortNumMapFallback xs =
  let
    mp = Array.foldl
      (\m x -> case Map.lookup x.k m of
        Just cur -> Map.insert x.k { rank: cur.rank, score: cur.score + x.s } m
        Nothing -> Map.insert x.k { rank: x.r, score: x.s } m
      )
      Map.empty
      xs
    sorted = Array.sortWith _.rank (Array.fromFoldable mp)
  in
    foldl (\acc e -> acc * 31 + e.rank * 7 + e.score) 0 sorted

main :: Effect Unit
main = do
  -- 1. Worklists
  log ("wl_str_int=" <> show (wlStrInt [ Tuple "a" 3, Tuple "long_worklist_label_unicode_é_12345" 2 ]))
  log ("wl_int_int=" <> show (wlIntInt [ Tuple (-3) 2, Tuple 5 3 ]))
  log ("wl_num_bool=" <> wlNumBool [ Tuple 2.0 true, Tuple (-0.0) false, Tuple nan true, Tuple infinity false ])
  log ("wl_char_str=" <> wlCharStr [ Tuple 'é' "abc", Tuple 'A' "xy" ])

  -- 2. ScopedEnvMaps (shadowing, restore across siblings, deep > 16 overflow, short + long keys)
  let
    tree =
      Deep 20
        (WithBind 1 "a" 1
          (WithBind 2 "very_long_scoped_key_name" 2
            (Leaf 1 "very_long_scoped_key_name")
            (Leaf 1005 "d_5"))
          (WithBind (-7) "a" 99
            (Leaf (-7) "a")
            (Leaf 1 "a")))
    strIntBase = Map.fromFoldable [ Tuple "a" 40, Tuple "very_long_scoped_key_name" 7 ]
    strNumBase = Map.fromFoldable [ Tuple "a" 1.5, Tuple "very_long_scoped_key_name" 2.5 ]
    strBoolBase = Map.fromFoldable [ Tuple "a" true, Tuple "very_long_scoped_key_name" false ]
    strCharBase = Map.fromFoldable [ Tuple "a" 'k', Tuple "very_long_scoped_key_name" 'm' ]
    strRecBase = Map.fromFoldable [ Tuple "a" { label: "base", weight: 9 }, Tuple "very_long_scoped_key_name" { label: "long", weight: 4 } ]
    intIntBase = Map.fromFoldable [ Tuple 1 40, Tuple (-7) 13 ]
    intNumBase = Map.fromFoldable [ Tuple 1 1.5, Tuple (-7) 2.5 ]
    intBoolBase = Map.fromFoldable [ Tuple 1 true, Tuple (-7) false ]
    intCharBase = Map.fromFoldable [ Tuple 1 'k', Tuple (-7) 'm' ]
    intRecBase = Map.fromFoldable [ Tuple 1 { label: "base", weight: 9 }, Tuple (-7) { label: "neg", weight: 4 } ]
  log ("se_str_int=" <> show (evalStrInt strIntBase tree))
  log ("se_str_num=" <> show (evalStrNum strNumBase tree))
  log ("se_str_bool=" <> show (evalStrBool strBoolBase tree))
  log ("se_str_char=" <> show (evalStrChar strCharBase tree))
  log ("se_str_rec=" <> show (evalStrRec strRecBase tree))
  log ("se_int_int=" <> show (evalIntInt intIntBase tree))
  log ("se_int_num=" <> show (evalIntNum intNumBase tree))
  log ("se_int_bool=" <> show (evalIntBool intBoolBase tree))
  log ("se_int_char=" <> show (evalIntChar intCharBase tree))
  log ("se_int_rec=" <> show (evalIntRec intRecBase tree))

  -- 3. Map.values fold + sortWith across key types
  log ("mv_int=" <> show (foldSortIntMap
    [ { k: 10, r: 2, s: 5, del: false }
    , { k: 2, r: 2, s: 3, del: false }
    , { k: 10, r: 9, s: 4, del: false }
    , { k: 5, r: 1, s: 8, del: false }
    , { k: 5, r: 1, s: 0, del: true }
    , { k: -3, r: 1, s: 6, del: false }
    ]))
  log ("mv_str=" <> show (foldSortStrMap
    [ { k: "beta", r: 2, s: 5, del: false }
    , { k: "alpha", r: 2, s: 3, del: false }
    , { k: "beta", r: 9, s: 4, del: false }
    , { k: "drop", r: 1, s: 8, del: false }
    , { k: "drop", r: 1, s: 0, del: true }
    , { k: "gamma", r: 1, s: 6, del: false }
    ]))
  log ("mv_ii=" <> show (foldSortPairIntIntMap
    [ { k: Tuple 2 1, r: 2, s: 5 }
    , { k: Tuple 1 9, r: 2, s: 3 }
    , { k: Tuple 2 1, r: 9, s: 4 }
    , { k: Tuple 0 0, r: 1, s: 6 }
    ]))
  log ("mv_is=" <> show (foldSortPairIntStrMap
    [ { k: Tuple 2 "b", r: 2, s: 5, del: false }
    , { k: Tuple 2 "a", r: 2, s: 3, del: false }
    , { k: Tuple 2 "b", r: 9, s: 4, del: false }
    , { k: Tuple 1 "z", r: 1, s: 8, del: false }
    , { k: Tuple 1 "z", r: 1, s: 0, del: true }
    , { k: Tuple 0 "c", r: 1, s: 6, del: false }
    ]))
  log ("mv_si=" <> show (foldSortPairStrIntMap
    [ { k: Tuple "b" 1, r: 2, s: 5 }
    , { k: Tuple "a" 9, r: 2, s: 3 }
    , { k: Tuple "b" 1, r: 9, s: 4 }
    , { k: Tuple "a" 2, r: 1, s: 6 }
    ]))
  -- IEEE-754 -0.0 and +0.0 compare equal in PureScript Ord Number!
  log ("mv_num=" <> show (foldSortNumMapFallback
    [ { k: 2.5, r: 2, s: 5 }
    , { k: -0.0, r: 2, s: 3 }
    , { k: 0.0, r: 9, s: 4 }
    , { k: -1.5, r: 1, s: 6 }
    ]))
