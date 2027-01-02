-- | Lightweight Cargo.toml parser and serializer for workspace dependency resolution.
module Purust.Cargo.Toml
  ( CargoDepSpec
  , CargoManifest
  , emptyDepSpec
  , emptyManifest
  , normalizeRustIdent
  , normalizeCargoKey
  , parseCargoToml
  , renderCargoDepLine
  , renderCargoDepSpec
  , mergeTokioRequiredFeatures
  , resolveRelativePath
  , parentDir
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))

type CargoDepSpec =
  { cargoKey :: String
  , version :: Maybe String
  , path :: Maybe String
  , git :: Maybe String
  , branch :: Maybe String
  , tag :: Maybe String
  , rev :: Maybe String
  , package :: Maybe String
  , registry :: Maybe String
  , defaultFeatures :: Maybe Boolean
  , features :: Array String
  , workspaceInherit :: Boolean
  , extraFields :: Array (Tuple String String)
  }

type CargoManifest =
  { dependencies :: Map String CargoDepSpec
  , patchSections :: Array String
  }

emptyDepSpec :: String -> CargoDepSpec
emptyDepSpec cargoKey =
  { cargoKey
  , version: Nothing
  , path: Nothing
  , git: Nothing
  , branch: Nothing
  , tag: Nothing
  , rev: Nothing
  , package: Nothing
  , registry: Nothing
  , defaultFeatures: Nothing
  , features: []
  , workspaceInherit: false
  , extraFields: []
  }

emptyManifest :: CargoManifest
emptyManifest =
  { dependencies: Map.empty
  , patchSections: []
  }

normalizeRustIdent :: String -> String
normalizeRustIdent = String.replaceAll (Pattern "-") (Replacement "_")

normalizeCargoKey :: String -> String
normalizeCargoKey = String.toLower <<< String.replaceAll (Pattern "_") (Replacement "-")

isReservedDep :: String -> Boolean
isReservedDep key =
  let norm = normalizeCargoKey key
  in norm == "purust-core"
       || norm == "perceus-ptr"
       || String.indexOf (Pattern "purs-") norm == Just 0

parentDir :: String -> String
parentDir p =
  let clean = stripTrailingSlashes (String.replaceAll (Pattern "\\") (Replacement "/") p)
  in case String.lastIndexOf (Pattern "/") clean of
    Nothing -> "."
    Just 0 -> "/"
    Just idx -> SCU.take idx clean

stripTrailingSlashes :: String -> String
stripTrailingSlashes s =
  if SCU.length s > 1 && SCU.takeRight 1 s == "/" then stripTrailingSlashes (SCU.dropRight 1 s)
  else s

isAbsPath :: String -> Boolean
isAbsPath p =
  SCU.take 1 p == "/"
    || (SCU.length p >= 2 && SCU.slice 1 2 p == ":")

resolveRelativePath :: String -> String -> String
resolveRelativePath baseDir rawPath =
  let
    normRaw = String.replaceAll (Pattern "\\") (Replacement "/") rawPath
    normBase = String.replaceAll (Pattern "\\") (Replacement "/") baseDir
    combined = if isAbsPath normRaw then normRaw else stripTrailingSlashes normBase <> "/" <> normRaw
    leadingSlash = SCU.take 1 combined == "/"
    segs = Array.filter (not <<< String.null) (String.split (Pattern "/") combined)
    collapsed = foldl step [] segs
    step acc seg
      | seg == "." = acc
      | seg == ".." =
          case Array.last acc of
            Just prev | prev /= ".." -> fromMaybe acc (Array.init acc)
            _ -> if leadingSlash then acc else Array.snoc acc ".."
      | otherwise = Array.snoc acc seg
    joined = String.joinWith "/" collapsed
  in
    if leadingSlash then "/" <> joined
    else if String.null joined then "."
    else joined

-- | Ensure `tokio` includes all features required by `Effect.Aff` and async FFI.
mergeTokioRequiredFeatures :: CargoDepSpec -> CargoDepSpec
mergeTokioRequiredFeatures spec =
  if Array.elem "full" spec.features then spec
  else
    let
      required = [ "rt-multi-thread", "time", "sync", "macros", "net", "io-util" ]
      existing = Set.fromFoldable spec.features
      missing = Array.filter (\f -> not (Set.member f existing)) required
    in spec { features = spec.features <> missing }

-- | Render a single `[workspace.dependencies]` TOML line.
renderCargoDepLine :: CargoDepSpec -> String
renderCargoDepLine spec =
  formatTomlKey spec.cargoKey <> " = " <> renderCargoDepSpec spec

renderCargoDepSpec :: CargoDepSpec -> String
renderCargoDepSpec spec =
  let
    simpleVersion = case spec.version of
      Just v
        | not (isJust spec.path)
            && not (isJust spec.git)
            && not (isJust spec.branch)
            && not (isJust spec.tag)
            && not (isJust spec.rev)
            && not (isJust spec.package)
            && not (isJust spec.registry)
            && not (isJust spec.defaultFeatures)
            && Array.null spec.features
            && Array.null spec.extraFields -> Just (quoteTomlString v)
      _ -> Nothing
  in case simpleVersion of
    Just s -> s
    Nothing ->
      let
        optStr k = case _ of
          Just v -> [ k <> " = " <> quoteTomlString v ]
          Nothing -> []
        optBool k = case _ of
          Just b -> [ k <> " = " <> (if b then "true" else "false") ]
          Nothing -> []
        feats =
          if Array.null spec.features then []
          else [ "features = [" <> String.joinWith ", " (map quoteTomlString spec.features) <> "]" ]
        extras = map (\(Tuple k v) -> formatTomlKey k <> " = " <> v) spec.extraFields
        fields = Array.concat
          [ optStr "package" spec.package
          , optStr "version" spec.version
          , optStr "path" spec.path
          , optStr "git" spec.git
          , optStr "branch" spec.branch
          , optStr "tag" spec.tag
          , optStr "rev" spec.rev
          , optStr "registry" spec.registry
          , optBool "default-features" spec.defaultFeatures
          , feats
          , extras
          ]
      in "{ " <> String.joinWith ", " fields <> " }"

formatTomlKey :: String -> String
formatTomlKey k =
  if isBareTomlKey k then k else quoteTomlString k

isBareTomlKey :: String -> Boolean
isBareTomlKey s =
  not (String.null s) && Array.all isBareChar (SCU.toCharArray s)
  where
  isBareChar c =
    (c >= 'a' && c <= 'z')
      || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9')
      || c == '_'
      || c == '-'

quoteTomlString :: String -> String
quoteTomlString s =
  "\"" <> escapeToml s <> "\""
  where
  escapeToml =
    String.replaceAll (Pattern "\t") (Replacement "\\t")
      <<< String.replaceAll (Pattern "\r") (Replacement "\\r")
      <<< String.replaceAll (Pattern "\n") (Replacement "\\n")
      <<< String.replaceAll (Pattern "\"") (Replacement "\\\"")
      <<< String.replaceAll (Pattern "\\") (Replacement "\\\\")

--------------------------------------------------------------------------------
-- TOML Parser for `[dependencies]`, `[workspace.dependencies]`, and `[patch.*]`
--------------------------------------------------------------------------------

data Section
  = SecOther
  | SecDeps Boolean                -- true = workspace.dependencies, false = dependencies
  | SecSubDep Boolean String       -- [dependencies.<name>] or [workspace.dependencies.<name>]
  | SecPatch String                -- [patch.<source>] header preserved verbatim

type ParseState =
  { section :: Section
  , pkgDeps :: Map String CargoDepSpec
  , wsDeps :: Map String CargoDepSpec
  , patchSections :: Array String
  , currentPatch :: Maybe (Array String)
  }

parseCargoToml :: String -> String -> String -> Either String CargoManifest
parseCargoToml manifestPath baseDir content = do
  stmts <- joinLogicalStatements (String.split (Pattern "\n") content)
  st <- Array.foldM (processStatement manifestPath baseDir) initState stmts
  let
    finalPatches = flushPatch st.currentPatch st.patchSections
    merged = mergeWorkspaceAndPkgDeps st.wsDeps st.pkgDeps
  Right { dependencies: merged, patchSections: finalPatches }
  where
  initState =
    { section: SecOther
    , pkgDeps: Map.empty
    , wsDeps: Map.empty
    , patchSections: []
    , currentPatch: Nothing
    }

flushPatch :: Maybe (Array String) -> Array String -> Array String
flushPatch Nothing patches = patches
flushPatch (Just lines) patches = Array.snoc patches (String.joinWith "\n" lines)

mergeWorkspaceAndPkgDeps :: Map String CargoDepSpec -> Map String CargoDepSpec -> Map String CargoDepSpec
mergeWorkspaceAndPkgDeps wsDeps pkgDeps =
  foldl mergeOne wsDeps (Map.toUnfoldable pkgDeps :: Array (Tuple String CargoDepSpec))
  where
  mergeOne acc (Tuple ident spec) =
    if spec.workspaceInherit then
      case Map.lookup ident wsDeps of
        Nothing -> Map.insert ident (spec { workspaceInherit = false }) acc
        Just base ->
          let
            mergedFeats = Array.nub (base.features <> spec.features)
            mergedDef = case spec.defaultFeatures of
              Just d -> Just d
              Nothing -> base.defaultFeatures
          in Map.insert ident (base { features = mergedFeats, defaultFeatures = mergedDef, workspaceInherit = false }) acc
    else
      Map.insert ident spec acc

-- | Strip comments outside strings and join multi-line `{ ... }` or `[ ... ]`
-- | statements into logical TOML lines (skipping multi-line string bodies).
joinLogicalStatements :: Array String -> Either String (Array String)
joinLogicalStatements rawLines = finish (foldl step { out: [], buf: "", depth: 0, multiQuote: Nothing } rawLines)
  where
  step st rawLine =
    case st.multiQuote of
      Just q ->
        let nextQ = if String.contains (Pattern q) rawLine then Nothing else Just q
        in st { multiQuote = nextQ }
      Nothing ->
        let
          clean = String.trim (stripTomlComment rawLine)
        in
          if String.null clean then st
          else case opensMultilineString clean of
            Just q -> st { multiQuote = Just q }
            Nothing ->
              let
                nextBuf = if String.null st.buf then clean else st.buf <> " " <> clean
                nextDepth = st.depth + bracketDelta clean
              in
                if nextDepth <= 0 then
                  { out: Array.snoc st.out nextBuf, buf: "", depth: 0, multiQuote: Nothing }
                else
                  { out: st.out, buf: nextBuf, depth: nextDepth, multiQuote: Nothing }
  finish st =
    if not (String.null st.buf) then Left "unclosed '[' or '{' in Cargo.toml"
    else Right st.out

opensMultilineString :: String -> Maybe String
opensMultilineString line =
  check "\"\"\"" (check "'''" Nothing)
  where
  check delim fallback =
    let parts = String.split (Pattern delim) line
    in if Array.length parts `mod` 2 == 0 then Just delim else fallback

stripTomlComment :: String -> String
stripTomlComment line = go 0 false false
  where
  chars = SCU.toCharArray line
  len = Array.length chars
  go i inDouble inSingle
    | i >= len = line
    | otherwise = case Array.index chars i of
        Nothing -> line
        Just '\\' | inDouble -> go (i + 2) inDouble inSingle
        Just '"' | not inSingle -> go (i + 1) (not inDouble) inSingle
        Just '\'' | not inDouble -> go (i + 1) inDouble (not inSingle)
        Just '#' | not inDouble && not inSingle -> SCU.take i line
        _ -> go (i + 1) inDouble inSingle

bracketDelta :: String -> Int
bracketDelta line = go 0 0 false false
  where
  chars = SCU.toCharArray line
  len = Array.length chars
  go i acc inDouble inSingle
    | i >= len = acc
    | otherwise = case Array.index chars i of
        Nothing -> acc
        Just '\\' | inDouble -> go (i + 2) acc inDouble inSingle
        Just '"' | not inSingle -> go (i + 1) acc (not inDouble) inSingle
        Just '\'' | not inDouble -> go (i + 1) acc inDouble (not inSingle)
        Just '[' | not inDouble && not inSingle -> go (i + 1) (acc + 1) inDouble inSingle
        Just ']' | not inDouble && not inSingle -> go (i + 1) (acc - 1) inDouble inSingle
        Just '{' | not inDouble && not inSingle -> go (i + 1) (acc + 1) inDouble inSingle
        Just '}' | not inDouble && not inSingle -> go (i + 1) (acc - 1) inDouble inSingle
        _ -> go (i + 1) acc inDouble inSingle

processStatement :: String -> String -> ParseState -> String -> Either String ParseState
processStatement manifestPath baseDir st stmt
  | SCU.take 2 stmt == "[[" =
      Right (st { section = SecOther, patchSections = flushPatch st.currentPatch st.patchSections, currentPatch = Nothing })
  | SCU.take 1 stmt == "[" && SCU.takeRight 1 stmt == "]" = do
      let inner = String.trim (SCU.slice 1 (SCU.length stmt - 1) stmt)
          patches' = flushPatch st.currentPatch st.patchSections
      segs <- parseDottedKey inner
      case segs of
        [ "dependencies" ] ->
          Right (st { section = SecDeps false, patchSections = patches', currentPatch = Nothing })
        [ "workspace", "dependencies" ] ->
          Right (st { section = SecDeps true, patchSections = patches', currentPatch = Nothing })
        [ "dependencies", name ] -> do
          validateDepName manifestPath name
          let ident = normalizeRustIdent name
              pkgDeps' = ensureSubDep name ident st.pkgDeps
          Right (st { section = SecSubDep false name, pkgDeps = pkgDeps', patchSections = patches', currentPatch = Nothing })
        [ "workspace", "dependencies", name ] -> do
          validateDepName manifestPath name
          let ident = normalizeRustIdent name
              wsDeps' = ensureSubDep name ident st.wsDeps
          Right (st { section = SecSubDep true name, wsDeps = wsDeps', patchSections = patches', currentPatch = Nothing })
        _ | Array.head segs == Just "patch" ->
          Right (st { section = SecPatch stmt, patchSections = patches', currentPatch = Just [ stmt ] })
        _ ->
          Right (st { section = SecOther, patchSections = patches', currentPatch = Nothing })
  | otherwise = case st.section of
      SecOther -> Right st
      SecPatch _ ->
        let rebased = rebasePatchLine baseDir stmt
        in Right (st { currentPatch = map (\ls -> Array.snoc ls rebased) st.currentPatch })
      SecDeps isWs -> do
        Tuple keyStr valStr <- splitKeyValue manifestPath stmt
        segs <- parseDottedKey keyStr
        case segs of
          [ name ] -> do
            validateDepName manifestPath name
            spec <- parseDepValue manifestPath baseDir name valStr
            insertDep manifestPath isWs name spec st
          [ name, field ] -> do
            validateDepName manifestPath name
            let ident = normalizeRustIdent name
                existing = fromMaybe (emptyDepSpec name) (Map.lookup ident (if isWs then st.wsDeps else st.pkgDeps))
            updated <- applyDepField manifestPath baseDir existing field valStr
            if isWs then Right (st { wsDeps = Map.insert ident updated st.wsDeps })
            else Right (st { pkgDeps = Map.insert ident updated st.pkgDeps })
          _ -> Left ("Unsupported dependency key in " <> manifestPath <> ": " <> keyStr)
      SecSubDep isWs name -> do
        Tuple keyStr valStr <- splitKeyValue manifestPath stmt
        segs <- parseDottedKey keyStr
        let field = String.joinWith "." segs
            ident = normalizeRustIdent name
            existing = fromMaybe (emptyDepSpec name) (Map.lookup ident (if isWs then st.wsDeps else st.pkgDeps))
        updated <- applyDepField manifestPath baseDir existing field valStr
        if isWs then Right (st { wsDeps = Map.insert ident updated st.wsDeps })
        else Right (st { pkgDeps = Map.insert ident updated st.pkgDeps })

ensureSubDep :: String -> String -> Map String CargoDepSpec -> Map String CargoDepSpec
ensureSubDep name ident m =
  if Map.member ident m then m else Map.insert ident (emptyDepSpec name) m

insertDep :: String -> Boolean -> String -> CargoDepSpec -> ParseState -> Either String ParseState
insertDep manifestPath isWs name spec st =
  let
    ident = normalizeRustIdent name
    target = if isWs then st.wsDeps else st.pkgDeps
  in case Map.lookup ident target of
    Just prev | prev.cargoKey /= name ->
      Left ("Colliding Cargo dependencies in " <> manifestPath <> ": '" <> prev.cargoKey <> "' and '" <> name <> "'")
    _ ->
      if isWs then Right (st { wsDeps = Map.insert ident spec st.wsDeps })
      else Right (st { pkgDeps = Map.insert ident spec st.pkgDeps })

validateDepName :: String -> String -> Either String Unit
validateDepName manifestPath name =
  if String.null name then
    Left ("Empty dependency name in " <> manifestPath)
  else if isReservedDep name then
    Left ("Reserved purust workspace dependency in " <> manifestPath <> ": " <> name)
  else
    Right unit

splitKeyValue :: String -> String -> Either String (Tuple String String)
splitKeyValue manifestPath stmt = go 0 false false
  where
  chars = SCU.toCharArray stmt
  len = Array.length chars
  go i inDouble inSingle
    | i >= len = Left ("Expected '=' in " <> manifestPath <> ": " <> stmt)
    | otherwise = case Array.index chars i of
        Nothing -> Left ("Expected '=' in " <> manifestPath <> ": " <> stmt)
        Just '\\' | inDouble -> go (i + 2) inDouble inSingle
        Just '"' | not inSingle -> go (i + 1) (not inDouble) inSingle
        Just '\'' | not inDouble -> go (i + 1) inDouble (not inSingle)
        Just '=' | not inDouble && not inSingle ->
          Right (Tuple (String.trim (SCU.take i stmt)) (String.trim (SCU.drop (i + 1) stmt)))
        _ -> go (i + 1) inDouble inSingle

parseDepValue :: String -> String -> String -> String -> Either String CargoDepSpec
parseDepValue manifestPath baseDir name raw =
  let trimmed = String.trim raw
  in
    if SCU.take 1 trimmed == "\"" || SCU.take 1 trimmed == "'" then do
      ver <- parseTomlString manifestPath trimmed
      Right ((emptyDepSpec name) { version = Just ver })
    else if SCU.take 1 trimmed == "{" && SCU.takeRight 1 trimmed == "}" then do
      let inner = String.trim (SCU.slice 1 (SCU.length trimmed - 1) trimmed)
      parts <- splitTopLevel ',' inner
      Array.foldM
        (\acc part -> do
          let p = String.trim part
          if String.null p then Right acc
          else do
            Tuple k v <- splitKeyValue manifestPath p
            segs <- parseDottedKey k
            applyDepField manifestPath baseDir acc (String.joinWith "." segs) v
        )
        (emptyDepSpec name)
        parts
    else
      Left ("Unsupported dependency value for '" <> name <> "' in " <> manifestPath <> ": " <> trimmed)

applyDepField :: String -> String -> CargoDepSpec -> String -> String -> Either String CargoDepSpec
applyDepField manifestPath baseDir spec field rawVal =
  case field of
    "version" -> (\v -> spec { version = Just v }) <$> parseTomlString manifestPath rawVal
    "path" -> (\p -> spec { path = Just (resolveRelativePath baseDir p) }) <$> parseTomlString manifestPath rawVal
    "git" -> (\g -> spec { git = Just g }) <$> parseTomlString manifestPath rawVal
    "branch" -> (\b -> spec { branch = Just b }) <$> parseTomlString manifestPath rawVal
    "tag" -> (\t -> spec { tag = Just t }) <$> parseTomlString manifestPath rawVal
    "rev" -> (\r -> spec { rev = Just r }) <$> parseTomlString manifestPath rawVal
    "package" -> (\p -> spec { package = Just p }) <$> parseTomlString manifestPath rawVal
    "registry" -> (\r -> spec { registry = Just r }) <$> parseTomlString manifestPath rawVal
    "default-features" -> (\b -> spec { defaultFeatures = Just b }) <$> parseTomlBool manifestPath rawVal
    "default_features" -> (\b -> spec { defaultFeatures = Just b }) <$> parseTomlBool manifestPath rawVal
    "features" -> (\fs -> spec { features = Array.nub (spec.features <> fs) }) <$> parseTomlStringArray manifestPath rawVal
    "workspace" -> (\b -> spec { workspaceInherit = b }) <$> parseTomlBool manifestPath rawVal
    "optional" -> Right spec
    _ -> Right (spec { extraFields = Array.snoc spec.extraFields (Tuple field (String.trim rawVal)) })

parseTomlBool :: String -> String -> Either String Boolean
parseTomlBool manifestPath raw = case String.trim raw of
  "true" -> Right true
  "false" -> Right false
  other -> Left ("Expected boolean in " <> manifestPath <> ", got: " <> other)

parseTomlStringArray :: String -> String -> Either String (Array String)
parseTomlStringArray manifestPath raw =
  let trimmed = String.trim raw
  in
    if SCU.take 1 trimmed == "[" && SCU.takeRight 1 trimmed == "]" then do
      let inner = String.trim (SCU.slice 1 (SCU.length trimmed - 1) trimmed)
      if String.null inner then Right []
      else do
        items <- splitTopLevel ',' inner
        Array.foldM
          (\acc item ->
            let t = String.trim item
            in if String.null t then Right acc
               else (\s -> Array.snoc acc s) <$> parseTomlString manifestPath t
          )
          []
          items
    else
      Left ("Expected array in " <> manifestPath <> ", got: " <> trimmed)

parseTomlString :: String -> String -> Either String String
parseTomlString manifestPath raw =
  let trimmed = String.trim raw
      len = SCU.length trimmed
  in
    if len >= 2 && SCU.take 1 trimmed == "'" && SCU.takeRight 1 trimmed == "'" then
      Right (SCU.slice 1 (len - 1) trimmed)
    else if len >= 2 && SCU.take 1 trimmed == "\"" && SCU.takeRight 1 trimmed == "\"" then
      unescapeDouble manifestPath (SCU.slice 1 (len - 1) trimmed)
    else
      Left ("Expected string in " <> manifestPath <> ", got: " <> trimmed)

unescapeDouble :: String -> String -> Either String String
unescapeDouble manifestPath inner = go 0 []
  where
  chars = SCU.toCharArray inner
  len = Array.length chars
  go i acc
    | i >= len = Right (SCU.fromCharArray acc)
    | otherwise = case Array.index chars i of
        Nothing -> Right (SCU.fromCharArray acc)
        Just '\\' -> case Array.index chars (i + 1) of
          Just '"' -> go (i + 2) (Array.snoc acc '"')
          Just '\\' -> go (i + 2) (Array.snoc acc '\\')
          Just 'n' -> go (i + 2) (Array.snoc acc '\n')
          Just 'r' -> go (i + 2) (Array.snoc acc '\r')
          Just 't' -> go (i + 2) (Array.snoc acc '\t')
          Just c -> go (i + 2) (Array.snoc acc c)
          Nothing -> Left ("Trailing backslash in string in " <> manifestPath)
        Just c -> go (i + 1) (Array.snoc acc c)

parseDottedKey :: String -> Either String (Array String)
parseDottedKey raw = do
  parts <- splitTopLevel '.' raw
  Array.foldM
    (\acc p ->
      let t = String.trim p
      in if String.null t then Right acc
         else if SCU.take 1 t == "\"" || SCU.take 1 t == "'" then
           (\s -> Array.snoc acc s) <$> parseTomlString "Cargo.toml" t
         else
           Right (Array.snoc acc t)
    )
    []
    parts

splitTopLevel :: Char -> String -> Either String (Array String)
splitTopLevel sep s = go 0 0 0 false false []
  where
  chars = SCU.toCharArray s
  len = Array.length chars
  go i start depth inDouble inSingle acc
    | i >= len =
        if inDouble || inSingle || depth /= 0 then
          Left ("Unclosed delimiter in Cargo.toml expression: " <> s)
        else
          Right (Array.snoc acc (SCU.slice start len s))
    | otherwise = case Array.index chars i of
        Nothing -> Right (Array.snoc acc (SCU.slice start len s))
        Just '\\' | inDouble -> go (i + 2) start depth inDouble inSingle acc
        Just '"' | not inSingle -> go (i + 1) start depth (not inDouble) inSingle acc
        Just '\'' | not inDouble -> go (i + 1) start depth inDouble (not inSingle) acc
        Just c | not inDouble && not inSingle && (c == '[' || c == '{') ->
          go (i + 1) start (depth + 1) inDouble inSingle acc
        Just c | not inDouble && not inSingle && (c == ']' || c == '}') ->
          go (i + 1) start (depth - 1) inDouble inSingle acc
        Just c | not inDouble && not inSingle && depth == 0 && c == sep ->
          go (i + 1) (i + 1) depth inDouble inSingle (Array.snoc acc (SCU.slice start i s))
        _ -> go (i + 1) start depth inDouble inSingle acc

-- | Rebase `path = "..."` inside a `[patch.*]` line against `baseDir`.
rebasePatchLine :: String -> String -> String
rebasePatchLine baseDir line = case splitKeyValue "Cargo.toml" line of
  Left _ -> line
  Right (Tuple k v) ->
    case parseDepValue "Cargo.toml" baseDir k v of
      Left _ -> line
      Right spec -> formatTomlKey k <> " = " <> renderCargoDepSpec spec
