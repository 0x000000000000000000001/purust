-- | Computes which generated ADTs and typeclass dictionaries can safely use
-- | `perceus_ptr::PerceusPtr` in threaded workspaces without breaking any
-- | hand-written `.rs` FFI file that expects `std::sync::Arc` (`Rc`).
module Purust.PerceusLowering
  ( ModulePerceusInfo
  , PerceusPlan
  , extractModulePerceusInfo
  , extractModulePerceusInfoFromParts
  , computePerceusPlan
  , precomputePerceusTypes
  , loadPerceusCache
  , savePerceusCache
  , perceusPlanKey
  , emitEnumFreezeAndAdt
  , emitClassFreezeAndAdt
  , isArenaEligibleAdt
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Purust.Cache.Bin as Bin

type ModulePerceusInfo =
  { adts :: Array String
  , hasUserFfi :: Boolean
  , ffiCandidatePure :: Boolean
  , ffiRcRefs :: Array String -- resolved "ModKey::Type" or "?:Ident"
  , ffiExtraPins :: Array String -- explicit `use Purs_...` imports + `Rc::new(T::...)` targets
  , ffiHasUnknownRc :: Boolean
  }

type PerceusPlan =
  { perceusTypes :: Array String
  , pureFfiMods :: Set String
  , planKey :: String
  }

type SavedPerceusCache =
  { planKey :: String
  , modules :: Map String ModulePerceusInfo
  }

perceusCachePath :: String -> String
perceusCachePath outDir = outDir <> "/.purust-perceus-plan.tsv"

-- | Extract generated ADT/class declarations and user-FFI `Rc`/`Arc` usage from a
-- | module's generated Rust source (before threaded lowering).
extractModulePerceusInfo :: String -> String -> ModulePerceusInfo
extractModulePerceusInfo modKey code =
  extractModulePerceusInfoFromParts modKey (extractAdtDecls code) (extractUserFfiSection code)

-- | Compute `ModulePerceusInfo` directly from pre-codegen ADT names and raw `.rs`
-- | FFI content so layout analyses can query the exact threaded `perceusTypes` set
-- | prior to emitting `purust_core` and module crates.
extractModulePerceusInfoFromParts :: String -> Array String -> Maybe String -> ModulePerceusInfo
extractModulePerceusInfoFromParts modKey adts mbFfi =
    case mbFfi of
      Nothing ->
        { adts
        , hasUserFfi: false
        , ffiCandidatePure: false
        , ffiRcRefs: []
        , ffiExtraPins: []
        , ffiHasUnknownRc: false
        }
      Just ffi ->
        let
          stripped = stripLineComments ffi
          aliases = extractUseAliases stripped
          localFfiTypes = extractLocalFfiTypes stripped
          rawRefs = extractRcTargets stripped
          resolved = map (resolveTarget modKey aliases localFfiTypes) rawRefs
          knownRefs = Array.nub (Array.mapMaybe identity resolved)
          rcNewRefs = Array.mapMaybe (resolveTarget modKey aliases localFfiTypes) (extractRcNewTypeTargets stripped)
          aliasVals = Array.fromFoldable (Map.values aliases)
          extraPins = Array.nub (aliasVals <> rcNewRefs)
          hasUnknown = Array.any (\r -> not (isJust r)) resolved
          hasUseRc = String.contains (Pattern "use std::rc::Rc;") stripped
          adtsSet = Set.fromFoldable adts
          usesUnqualifiedAliasRc = not hasUseRc && Array.any (\raw ->
            let t0 = String.trim raw
                t1 = fromMaybe t0 (String.stripPrefix (Pattern "super::") t0)
            in isSimpleIdent t1 && Map.member t1 aliases
          ) rawRefs
          candidatePure =
            not (Array.null rawRefs)
              && not hasUnknown
              && not usesUnqualifiedAliasRc
              && not (hasDisqualifyingFfiPattern hasUseRc aliases localFfiTypes adtsSet stripped)
        in
          { adts
          , hasUserFfi: true
          , ffiCandidatePure: candidatePure
          , ffiRcRefs: knownRefs
          , ffiExtraPins: extraPins
          , ffiHasUnknownRc: hasUnknown
          }

extractAdtDecls :: String -> Array String
extractAdtDecls src = Array.nub (scan "purust_core::purust_impl_adt!(" <> scan "purust_core::purust_impl_arena_adt!(")
  where
  scan marker = go marker (SCU.length marker) 0 []
  go marker mLen pos acc =
    case SCU.indexOf' (Pattern marker) pos src of
      Nothing -> acc
      Just idx ->
        let start = idx + mLen
        in case SCU.indexOf' (Pattern ");") start src of
          Nothing -> acc
          Just end ->
            let name = String.trim (SCU.slice start end src)
                nextAcc = if isSimpleIdent name then Array.snoc acc name else acc
            in go marker mLen (end + 2) nextAcc

extractUserFfiSection :: String -> Maybe String
extractUserFfiSection src =
  let padded = "\n" <> src
  in case SCU.indexOf (Pattern "\nmod __purust_ffi {\n") padded of
    Just start ->
      case SCU.indexOf' (Pattern "\n} // __purust_ffi_end") start padded of
        Just end -> Just (SCU.slice (start + 1) end padded)
        Nothing -> Nothing
    Nothing ->
      case SCU.indexOf (Pattern "\n// __PURUST_FFI_BEGIN__\n") padded of
        Just start ->
          let bodyStart = start + SCU.length "\n// __PURUST_FFI_BEGIN__\n"
          in case SCU.indexOf' (Pattern "\n// __PURUST_FFI_END__") bodyStart padded of
            Just end -> Just (SCU.slice bodyStart end padded)
            Nothing -> Nothing
        Nothing -> Nothing

extractLocalFfiTypes :: String -> Set String
extractLocalFfiTypes src =
  foldl addLine Set.empty (String.split (Pattern "\n") src)
  where
  addLine acc rawLine =
    let line = String.trim rawLine
        afterVis =
          fromMaybe line
            ( case String.stripPrefix (Pattern "pub(crate) ") line of
                Just r -> Just (String.trim r)
                Nothing -> case String.stripPrefix (Pattern "pub(super) ") line of
                  Just r -> Just (String.trim r)
                  Nothing -> map String.trim (String.stripPrefix (Pattern "pub ") line)
            )
        mbAfterKw =
          case String.stripPrefix (Pattern "struct ") afterVis of
            Just r -> Just r
            Nothing -> case String.stripPrefix (Pattern "enum ") afterVis of
              Just r -> Just r
              Nothing -> String.stripPrefix (Pattern "type ") afterVis
    in case mbAfterKw of
      Nothing -> acc
      Just rest ->
        let name = takeLeadingWord (String.trim rest)
        in if isSimpleIdent name then Set.insert name acc else acc

  takeLeadingWord s = go 0 (SCU.length s)
    where
    go i n
      | i >= n = SCU.slice 0 i s
      | otherwise = case SCU.charAt i s of
          Just c | isWordChar c -> go (i + 1) n
          _ -> SCU.slice 0 i s

stripLineComments :: String -> String
stripLineComments src =
  String.joinWith "\n" $ map stripLine (String.split (Pattern "\n") src)
  where
  stripLine line = case SCU.indexOf (Pattern "//") line of
    Just i -> SCU.slice 0 i line
    Nothing -> line

-- | Parse single- and multi-line `use Purs_Mod::Type [as Alias];` and
-- | `use Purs_Mod::{ Type1, Type2 as Alias };` items into `LocalName -> "Mod::OrigType"`.
extractUseAliases :: String -> Map String String
extractUseAliases src = go 0 Map.empty
  where
  needle = "use Purs_"
  nLen = SCU.length needle
  go pos acc =
    case SCU.indexOf' (Pattern needle) pos src of
      Nothing -> acc
      Just idx ->
        let boundaryOk = idx == 0 || not (maybe false isWordChar (SCU.charAt (idx - 1) src))
        in if not boundaryOk then go (idx + nLen) acc
           else case SCU.indexOf' (Pattern ";") (idx + nLen) src of
             Nothing -> acc
             Just semi ->
               let stmt = SCU.slice (idx + nLen) semi src
                   nextAcc = parseStmt stmt acc
               in go (semi + 1) nextAcc

  parseStmt stmt acc =
    case SCU.indexOf (Pattern "::") stmt of
      Nothing -> acc
      Just sep ->
        let modKey = String.trim (SCU.slice 0 sep stmt)
            afterSep = String.trim (SCU.drop (sep + 2) stmt)
        in if not (isSimpleIdent modKey) then acc
           else if SCU.charAt 0 afterSep == Just '{' then
             let inner = String.trim (SCU.drop 1 (fromMaybe afterSep (String.stripSuffix (Pattern "}") afterSep)))
                 items = map String.trim (String.split (Pattern ",") inner)
             in foldl (insertItem modKey) acc items
           else insertItem modKey acc afterSep

  insertItem modKey m rawItem =
    let item = String.trim rawItem
    in if String.null item then m
       else case SCU.indexOf (Pattern " as ") item of
         Just asIdx ->
           let orig = String.trim (SCU.slice 0 asIdx item)
               alias = String.trim (SCU.drop (asIdx + 4) item)
           in if isSimpleIdent orig && isSimpleIdent alias
              then Map.insert alias (modKey <> "::" <> orig) m
              else m
         Nothing ->
           if isSimpleIdent item then Map.insert item (modKey <> "::" <> item) m else m

extractRcNewTypeTargets :: String -> Array String
extractRcNewTypeTargets src = go 0 []
  where
  needle = "Rc::new("
  nLen = SCU.length needle
  go pos acc =
    case SCU.indexOf' (Pattern needle) pos src of
      Nothing -> acc
      Just idx ->
        let after = String.trim (SCU.drop (idx + nLen) src)
        in case SCU.indexOf (Pattern "::") after of
          Just sep ->
            let head = String.trim (SCU.slice 0 sep after)
                nextAcc =
                  if isSimpleIdent head then Array.snoc acc head
                  else case String.stripPrefix (Pattern "Purs_") head of
                    Just _ ->
                      let afterFirst = SCU.drop (sep + 2) after
                      in case SCU.indexOf (Pattern "::") afterFirst of
                        Just sep2 ->
                          let ty = String.trim (SCU.slice 0 sep2 afterFirst)
                          in if isSimpleIdent ty then Array.snoc acc (head <> "::" <> ty) else acc
                        Nothing -> acc
                    Nothing -> acc
            in go (idx + nLen) nextAcc
          Nothing -> go (idx + nLen) acc

hasDisqualifyingFfiPattern :: Boolean -> Map String String -> Set String -> Set String -> String -> Boolean
hasDisqualifyingFfiPattern hasUseRc aliases localFfiTypes adtsSet s =
  let
    commonBad =
      [ "std::sync::Arc"
      , "Arc<"
      , "Arc::"
      , "ClassShared"
      , "Value::Class("
      , "Rc<dyn "
      , "Arc<dyn "
      , "Weak"
      , "downgrade"
      , "new_cyclic"
      , "into_raw"
      , "from_raw"
      , "increment_strong_count"
      , "decrement_strong_count"
      ]
    aliasBad =
      if hasUseRc then
        if hasBareRcAssoc s then
          [ "Value::Array("
          , "Value::ByteArray("
          , "Value::IntArray("
          , "Value::Int32Array("
          , "Value::NumberArray("
          , "Value::Float32Array("
          , "Value::NativeRecord("
          , "Value::NativeArray("
          , "PurustSTBuf::Boxed("
          , "::Shared("
          ]
        else
          []
      else
        -- Without `use std::rc::Rc;`, `transformGeneratedForPerceus` rewrites
        -- explicit `std::rc::Rc<T>`, `unwrap_class_shared::<T>`, polymorphic
        -- `std::rc::Rc::{clone,make_mut,strong_count,ptr_eq}`, and explicit
        -- `std::rc::Rc::new(Target::...)` for Perceus ADTs. Keep Arc-only
        -- associated methods disqualified.
        [ "Rc::try_unwrap("
        , "Rc::get_mut("
        , "Rc::unwrap_or_clone("
        ]
    bareAssocWithoutUse = not hasUseRc && hasBareRcAssoc s
    unsafeRcNew = not hasUseRc && hasUnsafeFfiRcNew aliases localFfiTypes adtsSet s
  in
    bareAssocWithoutUse
      || unsafeRcNew
      || Array.any (\p -> String.contains (Pattern p) s) (commonBad <> aliasBad)

-- | For FFI files without `use std::rc::Rc;`, every `std::rc::Rc::new(...)` must
-- | either construct a known non-ADT container (kept as `Arc::new`) or name an
-- | explicit ADT / local type path that `rewritePerceusAdtNewCalls` can classify
-- | unambiguously without alias resolution.
hasUnsafeFfiRcNew :: Map String String -> Set String -> Set String -> String -> Boolean
hasUnsafeFfiRcNew aliases localFfiTypes adtsSet src = go 0
  where
  needle = "std::rc::Rc::new("
  nLen = SCU.length needle
  safePrefixes =
    [ "::Shared("
    , "Value::Class("
    , "Value::ClassShared("
    , "Value::Array("
    , "Value::ByteArray("
    , "Value::IntArray("
    , "Value::Int32Array("
    , "Value::NumberArray("
    , "Value::Float32Array("
    , "Value::NativeRecord("
    , "Value::NativeArray("
    , "PurustSTBuf::Boxed("
    ]
  safeArgPrefixes =
    [ "std::vec::Vec"
    , "vec!"
    , "Vec::"
    , "String::"
    , "std::collections::"
    , "std::sync::"
    , "std::cell::"
    , "RefCell::"
    , "Mutex::"
    , "RwLock::"
    , "HashMap::"
    , "HashSet::"
    ]
  go pos = case SCU.indexOf' (Pattern needle) pos src of
    Nothing -> false
    Just idx ->
      let beforeStart = if idx >= 24 then idx - 24 else 0
          before = SCU.slice beforeStart idx src
          after = String.trim (SCU.drop (idx + nLen) src)
          prefixSafe = Array.any (\p -> isJust (String.stripSuffix (Pattern p) before)) safePrefixes
          argSafe = Array.any (\a -> isJust (String.stripPrefix (Pattern a) after)) safeArgPrefixes
      in if prefixSafe || argSafe || isSafeExplicitRcNewTarget aliases localFfiTypes adtsSet after then
           go (idx + nLen)
         else
           true

isSafeExplicitRcNewTarget :: Map String String -> Set String -> Set String -> String -> Boolean
isSafeExplicitRcNewTarget aliases localFfiTypes adtsSet after =
  let
    afterScope =
      case String.stripPrefix (Pattern "super::") after of
        Just r -> r
        Nothing -> case String.stripPrefix (Pattern "crate::") after of
          Just r -> r
          Nothing -> fromMaybe after (String.stripPrefix (Pattern "self::") after)
    hasCtorFollow rest =
      let trimmed = String.trim rest
      in isJust (String.stripPrefix (Pattern "::") rest)
           || isJust (String.stripPrefix (Pattern "{") trimmed)
  in
    case String.stripPrefix (Pattern "Purs_") afterScope of
      Just rest ->
        case SCU.indexOf (Pattern "::") rest of
          Just sep ->
            let m = SCU.slice 0 sep rest
                afterMod = SCU.drop (sep + 2) rest
                ty = takeLeadingWordLocal afterMod
                tailRest = SCU.drop (SCU.length ty) afterMod
            in isSimpleIdent m && isSimpleIdent ty && hasCtorFollow tailRest
          Nothing -> false
      Nothing ->
        let ty = takeLeadingWordLocal afterScope
            tailRest = SCU.drop (SCU.length ty) afterScope
        in isSimpleIdent ty
             && hasCtorFollow tailRest
             && not (Map.member ty aliases)
             && (Set.member ty adtsSet || Set.member ty localFfiTypes)

takeLeadingWordLocal :: String -> String
takeLeadingWordLocal s = go 0 (SCU.length s)
  where
  go i n
    | i >= n = SCU.slice 0 i s
    | otherwise = case SCU.charAt i s of
        Just c | isWordChar c -> go (i + 1) n
        _ -> SCU.slice 0 i s

-- | True when unqualified `Rc::` (not `std::rc::Rc::`) appears in the FFI source.
-- | Without bare `Rc::`, rewriting `use std::rc::Rc;` to `PerceusPtr as Rc` can
-- | only affect `Rc<T>` type positions, which are all checked by `extractRcTargets`.
hasBareRcAssoc :: String -> Boolean
hasBareRcAssoc src = go 0
  where
  needle = "Rc::"
  nLen = SCU.length needle
  go pos = case SCU.indexOf' (Pattern needle) pos src of
    Nothing -> false
    Just idx ->
      let qualified = idx >= 9 && SCU.slice (idx - 9) idx src == "std::rc::"
          wordBefore = idx > 0 && maybe false isWordChar (SCU.charAt (idx - 1) src)
      in if not qualified && not wordBefore then true
         else go (idx + nLen)

-- Extract the immediate type argument inside every `Rc<...>` / `Arc<...>`
-- (handling nested `<>` cleanly).
extractRcTargets :: String -> Array String
extractRcTargets src = go 0 []
  where
  n = SCU.length src
  go pos acc
    | pos >= n = acc
    | otherwise =
        case findNextRcOpen pos of
          Nothing -> acc
          Just openIdx ->
            case findMatchingClose (openIdx + 1) 1 of
              Nothing -> acc
              Just closeIdx ->
                let inner = String.trim (SCU.slice (openIdx + 1) closeIdx src)
                in go (closeIdx + 1) (Array.snoc acc inner)

  findNextRcOpen i =
    let
      candidates =
        [ { idx: SCU.indexOf' (Pattern "Rc<") i src, len: 2, wordBoundary: true }
        , { idx: SCU.indexOf' (Pattern "Arc<") i src, len: 3, wordBoundary: true }
        , { idx: SCU.indexOf' (Pattern "unwrap_class_shared::<") i src, len: 21, wordBoundary: false }
        , { idx: SCU.indexOf' (Pattern "into_class_shared::<") i src, len: 19, wordBoundary: false }
        , { idx: SCU.indexOf' (Pattern "borrow_class_shared::<") i src, len: 21, wordBoundary: false }
        ]
      valid = Array.mapMaybe (\c -> case c.idx of
        Just idx -> Just { idx, len: c.len, wordBoundary: c.wordBoundary }
        Nothing -> Nothing
      ) candidates
      best = foldl (\acc cur -> case acc of
        Nothing -> Just cur
        Just prev -> if cur.idx < prev.idx then Just cur else Just prev
      ) Nothing valid
    in case best of
      Nothing -> Nothing
      Just { idx, len, wordBoundary } ->
        let boundaryOk = not wordBoundary || idx == 0 || not (maybe false isWordChar (SCU.charAt (idx - 1) src))
        in if boundaryOk then Just (idx + len)
           else findNextRcOpen (idx + len + 1)

  findMatchingClose i depth
    | i >= n = Nothing
    | otherwise = case SCU.charAt i src of
        Just '<' -> findMatchingClose (i + 1) (depth + 1)
        Just '>' -> if depth == 1 then Just i else findMatchingClose (i + 1) (depth - 1)
        Just '\n' -> Nothing
        _ -> findMatchingClose (i + 1) depth

resolveTarget :: String -> Map String String -> Set String -> String -> Maybe String
resolveTarget modKey aliases localFfiTypes raw =
  let
    t0 = String.trim raw
    t1 = fromMaybe t0 (String.stripPrefix (Pattern "super::") t0)
  in
    case String.stripPrefix (Pattern "Purs_") t1 of
      Just rest ->
        case SCU.indexOf (Pattern "::") rest of
          Just sep ->
            let m = SCU.slice 0 sep rest
                ty = String.trim (SCU.drop (sep + 2) rest)
            in if isSimpleIdent m && isSimpleIdent ty then Just (m <> "::" <> ty) else Nothing
          Nothing -> Nothing
      Nothing ->
        case String.stripPrefix (Pattern "crate::") t1 of
          Just ty | isSimpleIdent ty ->
            if Set.member ty localFfiTypes then Nothing else Just (modKey <> "::" <> ty)
          _ ->
            case String.stripPrefix (Pattern "self::") t1 of
              Just ty | isSimpleIdent ty ->
                if Set.member ty localFfiTypes then Nothing else Just (modKey <> "::" <> ty)
              _ ->
                if isSimpleIdent t1 then
                  if Set.member t1 localFfiTypes then Nothing
                  else case Map.lookup t1 aliases of
                    Just full -> Just full
                    Nothing -> Just ("?:" <> t1)
                else Nothing

isWordChar :: Char -> Boolean
isWordChar c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c == '_'

isSimpleIdent :: String -> Boolean
isSimpleIdent s =
  let len = SCU.length s
  in len > 0 && go 0 len
  where
  go i len
    | i >= len = true
    | otherwise = case SCU.charAt i s of
        Just c | isWordChar c -> go (i + 1) len
        _ -> false

-- | Fixed-point computation of `perceusTypes` and `pureFfiMods` across the workspace.
computePerceusPlan :: Map String ModulePerceusInfo -> PerceusPlan
computePerceusPlan infoByMod =
  let
    entries = Map.toUnfoldable infoByMod :: Array (Tuple String ModulePerceusInfo)
    allAdts = foldl (\acc (Tuple mk info) ->
      foldl (\s ty -> Set.insert (mk <> "::" <> ty) s) acc info.adts
    ) Set.empty entries

    adtsByTypeName :: Map String (Array String)
    adtsByTypeName = foldl (\acc (Tuple mk info) ->
      foldl (\m ty ->
        let full = mk <> "::" <> ty
        in Map.alter (\cur -> Just (Array.snoc (fromMaybe [] cur) full)) ty m
      ) acc info.adts
    ) Map.empty entries

    expandRef mk ref =
      case String.stripPrefix (Pattern "?:") ref of
        Nothing ->
          if Set.member ref allAdts then Just [ ref ] else Nothing
        Just ty ->
          let localKey = mk <> "::" <> ty
          in if Set.member localKey allAdts then Just [ localKey ]
             else case Map.lookup ty adtsByTypeName of
               Just hits | not (Array.null hits) -> Just hits
               _ -> Nothing

    -- A candidate pure FFI file is only pure if EVERY one of its resolved Rc<T>
    -- targets actually refers to a generated ADT/class in `allAdts`.
    classify (Tuple mk info) =
      let
        expanded = map (expandRef mk) info.ffiRcRefs
        allInGenerated = Array.all isJust expanded
        resolvedAdtRefs = Array.nub (Array.concat (Array.catMaybes expanded))
        resolvedExtraPins = Array.nub (Array.concat (Array.catMaybes (map (expandRef mk) info.ffiExtraPins)))
        isPureCand = info.ffiCandidatePure && allInGenerated
      in { mk, info, resolvedAdtRefs, resolvedExtraPins, isPureCand }

    classified = map classify entries
    initialPinned = foldl (\acc c ->
      if c.info.hasUserFfi && not c.isPureCand then
        foldl (flip Set.insert) (foldl (flip Set.insert) acc c.resolvedAdtRefs) c.resolvedExtraPins
      else acc
    ) Set.empty classified

    initialPure = Array.filter _.isPureCand classified

    fixpoint pinned pureCands =
      let
        { yes: stillPure, no: demoted } = Array.partition
          (\c -> not (Array.any (\ref -> Set.member ref pinned) c.resolvedAdtRefs))
          pureCands
      in if Array.null demoted then
           { pinned, pureMods: Set.fromFoldable (map _.mk stillPure) }
         else
           let nextPinned = foldl (\acc c ->
                 foldl (flip Set.insert) (foldl (flip Set.insert) acc c.resolvedAdtRefs) c.resolvedExtraPins
               ) pinned demoted
           in fixpoint nextPinned stillPure

    { pinned, pureMods } = fixpoint initialPinned initialPure
    perceusArr = Array.sort (Set.toUnfoldable (Set.difference allAdts pinned) :: Array String)
    pureArr = Array.sort (Set.toUnfoldable pureMods :: Array String)
    planKey = Bin.sha256Utf8 (String.joinWith "\n" perceusArr <> "\n--\n" <> String.joinWith "\n" pureArr)
  in
    { perceusTypes: perceusArr
    , pureFfiMods: pureMods
    , planKey
    }

perceusPlanKey :: PerceusPlan -> String
perceusPlanKey = _.planKey

precomputePerceusTypes :: Array { modKey :: String, adts :: Array String, ffiContent :: String } -> Set String
precomputePerceusTypes mods =
  let
    infoMap = Map.fromFoldable $ map (\m ->
      let mbFfi = if String.null (String.trim m.ffiContent) then Nothing else Just m.ffiContent
      in Tuple m.modKey (extractModulePerceusInfoFromParts m.modKey m.adts mbFfi)
    ) mods
    plan = computePerceusPlan infoMap
  in
    Set.fromFoldable plan.perceusTypes

loadPerceusCache :: String -> Effect (Maybe SavedPerceusCache)
loadPerceusCache outDir = do
  let path = perceusCachePath outDir
  exists <- FS.exists path
  if not exists then pure Nothing
  else do
    raw <- FS.readTextFile UTF8 path
    case Array.uncons (String.split (Pattern "\n") raw) of
      Nothing -> pure Nothing
      Just { head: keyLine, tail } ->
        case String.stripPrefix (Pattern "KEY\t") keyLine of
          Nothing -> pure Nothing
          Just planKey ->
            let parsed = Array.mapMaybe parseRow tail
            in pure (Just { planKey, modules: Map.fromFoldable parsed })
  where
  parseRow line =
    if String.null line then Nothing
    else case String.split (Pattern "\t") line of
      [ mk, adtsStr, flagsStr, refsStr, extraStr ] ->
        let
          splitList s = if String.null s then [] else String.split (Pattern ",") s
          flags = String.split (Pattern ",") flagsStr
          hasUserFfi = Array.index flags 0 == Just "1"
          ffiCandidatePure = Array.index flags 1 == Just "1"
          ffiHasUnknownRc = Array.index flags 2 == Just "1"
        in Just $ Tuple mk
          { adts: splitList adtsStr
          , hasUserFfi
          , ffiCandidatePure
          , ffiRcRefs: splitList refsStr
          , ffiExtraPins: splitList extraStr
          , ffiHasUnknownRc
          }
      _ -> Nothing

savePerceusCache :: String -> String -> Map String ModulePerceusInfo -> Effect Unit
savePerceusCache outDir planKey modules = do
  let
    b x = if x then "1" else "0"
    rows = map (\(Tuple mk info) ->
      mk <> "\t"
        <> String.joinWith "," info.adts <> "\t"
        <> b info.hasUserFfi <> "," <> b info.ffiCandidatePure <> "," <> b info.ffiHasUnknownRc <> "\t"
        <> String.joinWith "," info.ffiRcRefs <> "\t"
        <> String.joinWith "," info.ffiExtraPins
    ) (Map.toUnfoldable modules :: Array (Tuple String ModulePerceusInfo))
    content = "KEY\t" <> planKey <> "\n" <> String.joinWith "\n" rows <> "\n"
  FS.writeTextFile UTF8 (perceusCachePath outDir) content

maybe :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe def f = case _ of
  Nothing -> def
  Just a -> f a

-- | Whether a generated sum ADT is eligible for phase-arena bump allocation.
-- | Excludes custom maps, unboxed value enums, single-constructor state/cursor
-- | wrappers (which rely on unique in-place reuse), and transient stdlib containers
-- | and iteration/control-flow ADTs.
isArenaEligibleAdt :: String -> String -> Boolean -> Boolean -> Int -> Boolean
isArenaEligibleAdt modNameStr declName isCustomMap isValueEnum ctorCount =
  not isCustomMap
    && not isValueEnum
    && ctorCount >= 2
    && not (Array.elem (modNameStr <> "." <> declName)
      [ "Data_Map_Internal.Map", "Data_Map_Internal.MapIter", "Data_Map_Internal.MapIterStep"
      , "Data_List_Types.List", "Data_List_Internal.Set", "Data_List_Internal.TreeContext"
      , "Data_Maybe.Maybe", "Data_Either.Either", "Data_Tuple.Tuple", "Data_NonEmpty.NonEmpty"
      , "Control_Monad_Rec_Class.Step"
      ])

-- | Emit `PurustFreeze` and `purust_impl_adt!` (or `purust_impl_arena_adt!` for
-- | immutable multi-constructor ADTs eligible for phase-arena bump allocation).
emitEnumFreezeAndAdt :: String -> Boolean -> Boolean -> Boolean -> Array { ctorName :: String, arity :: Int } -> String
emitEnumFreezeAndAdt enumName isCustomMap isValueEnum arenaEligible ctors =
  let
    freezeImpl =
      if isCustomMap then ""
      else if isValueEnum || Array.null ctors then
        "impl purust_core::PurustFreeze for " <> enumName <> " {}\n"
      else
        let arms = map (\c ->
              if c.arity == 0 then "Self::" <> c.ctorName <> " => {}"
              else
                let binds = map (\i -> "f" <> show i) (Array.range 0 (c.arity - 1))
                    calls = map (\b -> "purust_core::PurustFreeze::freeze_immortal(" <> b <> ");") binds
                in "Self::" <> c.ctorName <> "(" <> String.joinWith ", " binds <> ") => { " <> String.joinWith " " calls <> " }"
            ) ctors
        in "impl purust_core::PurustFreeze for " <> enumName <> " { fn freeze_immortal(&self) { match self { " <> String.joinWith " " arms <> " } } }\n"
    implMacro = if arenaEligible then "purust_core::purust_impl_arena_adt!(" else "purust_core::purust_impl_adt!("
  in freezeImpl <> implMacro <> enumName <> ");\n"

-- | Emit `PurustFreeze` and `purust_impl_adt!` glue for a generated class struct.
emitClassFreezeAndAdt :: String -> Array String -> String
emitClassFreezeAndAdt className fields =
  let body = String.joinWith " " (map (\f -> "purust_core::PurustFreeze::freeze_immortal(&self." <> f <> ");") fields)
  in "impl purust_core::PurustFreeze for " <> className <> " { fn freeze_immortal(&self) { " <> body <> " } }\n"
       <> "purust_core::purust_impl_adt!(" <> className <> ");\n"
