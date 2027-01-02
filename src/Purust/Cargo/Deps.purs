-- | Built-in stdlib Cargo crate catalog, Rust FFI crate scanner, and workspace dependency resolution.
module Purust.Cargo.Deps
  ( CargoCatalog
  , ResolvedWorkspaceCargo
  , stdlibCargoDeps
  , emptyCargoCatalog
  , loadCargoCatalog
  , checkLegacyCargoSidecar
  , scanRustExternalCrates
  , resolveWorkspaceCargo
  , renderCrateWorkspaceDeps
  , syncCargoLock
  , encodeCrateList
  , decodeCrateList
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import Purust.Cache.Bin as Bin
import Purust.Cargo.Toml
  ( CargoDepSpec
  , emptyDepSpec
  , mergeTokioRequiredFeatures
  , normalizeRustIdent
  , parentDir
  , parseCargoToml
  , renderCargoDepLine
  , renderCargoDepSpec
  , resolveRelativePath
  )
import Purust.Ffi.Lexer (TokKind(..), Token, tokenize)

type CargoCatalog =
  { manifestPath :: Maybe String
  , lockPath :: Maybe String
  , userDeps :: Map String CargoDepSpec
  , stdlibDeps :: Map String CargoDepSpec
  , patchSections :: Array String
  }

type ResolvedWorkspaceCargo =
  { workspaceDepsToml :: String
  , patchToml :: String
  , mimallocSpec :: String
  , cargoKeyByIdent :: Map String String
  }

-- | Official crates used by `purust-*` stdlib packages and the `purust` runtime.
-- | Pure PureScript projects using official `purust-*` libraries need zero Cargo.toml;
-- | a user's root Cargo.toml always takes precedence over these defaults.
stdlibCargoDeps :: Map String CargoDepSpec
stdlibCargoDeps = Map.fromFoldable $ map (\s -> Tuple (normalizeRustIdent s.cargoKey) s)
  [ (emptyDepSpec "fancy-regex") { version = Just "0.13" }
  , (emptyDepSpec "libc") { version = Just "0.2.189" }
  , (emptyDepSpec "num-bigint-dig") { version = Just "0.8.6", defaultFeatures = Just false }
  , (emptyDepSpec "num-traits") { version = Just "0.2.19" }
  , (emptyDepSpec "rand") { version = Just "0.10.2" }
  , (emptyDepSpec "regex-automata")
      { version = Just "0.4"
      , defaultFeatures = Just false
      , features = [ "alloc", "syntax", "meta", "nfa", "dfa", "hybrid" ]
      }
  , (emptyDepSpec "rustls")
      { version = Just "0.23"
      , defaultFeatures = Just false
      , features = [ "ring", "std", "tls12" ]
      }
  , (emptyDepSpec "rustls-pki-types")
      { version = Just "1"
      , features = [ "std" ]
      }
  , (emptyDepSpec "ryu-js") { version = Just "1.0.3" }
  , (emptyDepSpec "tokio")
      { version = Just "1.53.1"
      , features = [ "rt-multi-thread", "time", "sync", "macros", "net", "io-util" ]
      }
  , (emptyDepSpec "uuid")
      { version = Just "1.26.1"
      , features = [ "v3", "v4", "v5" ]
      }
  , (emptyDepSpec "webpki-roots") { version = Just "1" }
  ]

emptyCargoCatalog :: CargoCatalog
emptyCargoCatalog =
  { manifestPath: Nothing
  , lockPath: Nothing
  , userDeps: Map.empty
  , stdlibDeps: stdlibCargoDeps
  , patchSections: []
  }

loadCargoCatalog :: Maybe String -> Effect (Either String CargoCatalog)
loadCargoCatalog explicitPath = do
  cwd <- Process.cwd
  case explicitPath of
    Just p -> do
      exists <- FS.exists p
      if not exists then
        pure (Left ("Cargo manifest not found: " <> p))
      else
        readAndParse cwd p
    Nothing -> do
      hasDefault <- FS.exists "Cargo.toml"
      if hasDefault then
        readAndParse cwd "Cargo.toml"
      else do
        hasRootLock <- FS.exists "Cargo.lock"
        let lockPath = if hasRootLock then Just (resolveRelativePath cwd "Cargo.lock") else Nothing
        pure (Right (emptyCargoCatalog { lockPath = lockPath }))
  where
  readAndParse cwd path = do
    content <- FS.readTextFile UTF8 path
    let
      absPath = resolveRelativePath cwd path
      baseDir = parentDir absPath
      candidateLock = baseDir <> "/Cargo.lock"
    hasLock <- FS.exists candidateLock
    case parseCargoToml path baseDir content of
      Left err -> pure (Left err)
      Right manifest ->
        pure $ Right
          { manifestPath: Just absPath
          , lockPath: if hasLock then Just candidateLock else Nothing
          , userDeps: manifest.dependencies
          , stdlibDeps: stdlibCargoDeps
          , patchSections: manifest.patchSections
          }

-- | Fail fast if a removed legacy `.rs.cargo.json` sidecar is still present.
checkLegacyCargoSidecar :: String -> Effect (Either String Unit)
checkLegacyCargoSidecar ffiPath = do
  let legacyPath = ffiPath <> ".cargo.json"
  exists <- FS.exists legacyPath
  if exists then
    pure $ Left $
      "Legacy FFI Cargo manifest is no longer supported: " <> legacyPath
        <> "\nMove its dependencies into a standard Cargo.toml at the project root (or pass --cargo-toml <path>) and remove the .rs.cargo.json file."
  else
    pure (Right unit)

encodeCrateList :: Array String -> String
encodeCrateList crates = String.joinWith "\n" (Array.sort (Array.nub crates))

decodeCrateList :: String -> Array String
decodeCrateList raw =
  if String.null raw then []
  else Array.filter (not <<< String.null) (String.split (Pattern "\n") raw)

-- | Copy the project's root `Cargo.lock` into the generated workspace when
-- | missing or changed, without clobbering Cargo's workspace member updates on
-- | unchanged rebuilds.
syncCargoLock :: CargoCatalog -> String -> Effect Unit
syncCargoLock catalog outDir = case catalog.lockPath of
  Nothing -> pure unit
  Just srcLock -> do
    content <- FS.readTextFile UTF8 srcLock
    let sha = Bin.sha256Utf8 content
        dstLock = outDir <> "/Cargo.lock"
        stampPath = outDir <> "/.purust-cargo-lock.sha"
    dstExists <- FS.exists dstLock
    stampMatches <- if dstExists then do
        hasStamp <- FS.exists stampPath
        if hasStamp then (_ == sha) <$> FS.readTextFile UTF8 stampPath
        else pure false
      else pure false
    when (not stampMatches) do
      FS.writeTextFile UTF8 dstLock content
      FS.writeTextFile UTF8 stampPath sha

-- | Resolve all external crate references across reachable workspace modules
-- | against user `Cargo.toml` (taking priority) and the built-in stdlib catalog.
resolveWorkspaceCargo
  :: CargoCatalog
  -> Boolean
  -> Array { modKey :: String, ffiPath :: Maybe String, crates :: Array String }
  -> Either String ResolvedWorkspaceCargo
resolveWorkspaceCargo catalog threaded modules =
  let
    -- Map each referenced Rust crate ident to the modules referencing it.
    refsByIdent :: Map String (Array { modKey :: String, ffiPath :: Maybe String })
    refsByIdent = foldl (\acc m ->
      foldl (\a ident ->
        Map.alter (Just <<< maybe [ { modKey: m.modKey, ffiPath: m.ffiPath } ] (\xs -> Array.snoc xs { modKey: m.modKey, ffiPath: m.ffiPath })) ident a
      ) acc m.crates
    ) Map.empty modules

    step (Tuple ident owners) acc =
      case Map.lookup ident catalog.userDeps of
        Just userSpec ->
          let spec = if ident == "tokio" && threaded then mergeTokioRequiredFeatures userSpec else userSpec
          in acc { resolved = Map.insert ident spec acc.resolved }
        Nothing -> case Map.lookup ident catalog.stdlibDeps of
          Just stdSpec ->
            acc { resolved = Map.insert ident stdSpec acc.resolved }
          Nothing ->
            acc { missing = Array.snoc acc.missing (Tuple ident owners) }

    checked = foldl (flip step) { resolved: Map.empty, missing: [] } (Map.toUnfoldable refsByIdent :: Array _)
  in
    if not (Array.null checked.missing) then
      Left (formatMissingDeps catalog.manifestPath checked.missing)
    else
      let
        specs = Array.sortBy (\a b -> compare a.cargoKey b.cargoKey) (Array.fromFoldable (Map.values checked.resolved))
        workspaceDepsToml =
          if Array.null specs then ""
          else "[workspace.dependencies]\n" <> String.joinWith "\n" (map renderCargoDepLine specs) <> "\n\n"
        patchToml =
          if Array.null catalog.patchSections then ""
          else "\n" <> String.joinWith "\n\n" catalog.patchSections <> "\n"
        mimallocSpec = case Map.lookup "mimalloc" catalog.userDeps of
          Just spec -> renderCargoDepSpec spec
          Nothing -> "\"0.1.32\""
        cargoKeyByIdent = map _.cargoKey checked.resolved
      in Right { workspaceDepsToml, patchToml, mimallocSpec, cargoKeyByIdent }
  where
  maybe def f = case _ of
    Nothing -> def
    Just x -> f x

formatMissingDeps :: Maybe String -> Array (Tuple String (Array { modKey :: String, ffiPath :: Maybe String })) -> String
formatMissingDeps mbManifest missing =
  String.joinWith "\n\n" (map formatOne missing)
  where
  manifestHint = case mbManifest of
    Just p -> p
    Nothing -> "Cargo.toml"
  formatOne (Tuple ident owners) =
    let
      dashed = String.replaceAll (Pattern "_") (Replacement "-") ident
      crateHint = if dashed == ident then "`" <> ident <> "`" else "`" <> ident <> "` (or `" <> dashed <> "`)"
      locs = Array.nub $ map (\o -> fromMaybe o.modKey o.ffiPath) owners
    in
      "Missing Cargo dependency " <> crateHint <> " referenced by " <> String.joinWith ", " locs <> ".\n"
        <> "Add it under [dependencies] in " <> manifestHint <> " (for example `cargo add " <> dashed <> "`), or pass --cargo-toml <path>."

-- | Render `{ workspace = true }` lines for a member crate's `[dependencies]`.
renderCrateWorkspaceDeps :: Map String String -> Array String -> String
renderCrateWorkspaceDeps cargoKeyByIdent crates =
  let
    keys = Array.sort <<< Array.nub $ Array.mapMaybe (\ident -> Map.lookup ident cargoKeyByIdent) crates
  in
    if Array.null keys then ""
    else String.joinWith "\n" (map (\k -> k <> " = { workspace = true }") keys) <> "\n"

--------------------------------------------------------------------------------
-- Rust External Crate Reference Scanner (lexer-based, comment/string safe)
--------------------------------------------------------------------------------

-- | Scan Rust source code for external crate identifiers referenced via
-- | `extern crate`, `use`, or qualified paths (`crate_name::item`).
scanRustExternalCrates :: String -> Array String
scanRustExternalCrates src
  | String.null src = []
  | otherwise =
      let
        toks = tokenize src
        pass1 = collectDeclsAndUses toks
        pass1Crates = Set.filter (\ident -> isCandidateCrate ident && not (Set.member ident pass1.localDecls)) pass1.crates
        pass2Excluded = Set.union pass1.localDecls pass1.importedNames
        pass2Crates = Set.filter isCandidateCrate (collectQualifiedPaths toks pass2Excluded)
      in Array.sort (Set.toUnfoldable (Set.union pass1Crates pass2Crates))

type Pass1State =
  { localDecls :: Set String
  , importedNames :: Set String
  , crates :: Set String
  }

collectDeclsAndUses :: Array Token -> Pass1State
collectDeclsAndUses toks = go 0 { localDecls: Set.empty, importedNames: Set.empty, crates: Set.empty }
  where
  len = Array.length toks
  at i = map _.kind (Array.index toks i)

  go i st
    | i >= len = st
    | otherwise = case at i of
        Just (TokIdent "extern" _) | at (i + 1) == Just (TokIdent "crate" "crate") ->
          case at (i + 2) of
            Just (TokIdent raw clean) | raw == clean ->
              let
                st1 = st { crates = Set.insert clean st.crates }
              in case at (i + 3), at (i + 4) of
                Just (TokIdent "as" _), Just (TokIdent _ alias) ->
                  go (i + 5) (st1 { importedNames = Set.insert alias st1.importedNames })
                _, _ ->
                  go (i + 3) st1
            _ -> go (i + 2) st
        Just (TokIdent "use" _) ->
          let
            endIdx = findSemi (i + 1)
            res = parseUseTree toks (i + 1) endIdx
          in go (endIdx + 1)
               { localDecls: st.localDecls
               , importedNames: Set.union st.importedNames res.imported
               , crates: Set.union st.crates res.crates
               }
        Just (TokIdent kw _) | isTypeOrModDeclKeyword kw ->
          case at (i + 1) of
            Just (TokIdent _ name) ->
              go (i + 2) (st { localDecls = Set.insert name st.localDecls })
            _ -> go (i + 1) st
        _ -> go (i + 1) st

  findSemi idx
    | idx >= len = len
    | otherwise = case at idx of
        Just (TokPunct ";") -> idx
        _ -> findSemi (idx + 1)

-- | Only modules and types live in the namespace that can precede `::ident`.
-- | Functions, consts, and statics live in the value namespace and must not
-- | mask an identically named external crate (e.g. `pub fn rand() { rand::random() }`).
isTypeOrModDeclKeyword :: String -> Boolean
isTypeOrModDeclKeyword = case _ of
  "mod" -> true
  "struct" -> true
  "enum" -> true
  "trait" -> true
  "type" -> true
  "union" -> true
  _ -> false

-- | Parse the body of a `use ...;` tree (tokens in `[start, end)`), extracting
-- | top-level crate root candidates and all imported leaf/alias identifiers.
parseUseTree :: Array Token -> Int -> Int -> { crates :: Set String, imported :: Set String }
parseUseTree toks start end =
  let res = parseBranch start true Nothing
  in { crates: res.crates, imported: res.imported }
  where
  at i = if i < end then map _.kind (Array.index toks i) else Nothing

  parseBranch idx isRoot parentSeg =
    let
      idx0 = if at idx == Just (TokPunct "::") then idx + 1 else idx
    in case at idx0 of
      Just (TokPunct "{") ->
        parseGroup (idx0 + 1) isRoot parentSeg Set.empty Set.empty
      Just (TokPunct "*") ->
        { next: idx0 + 1, crates: Set.empty, imported: Set.empty }
      Just (TokIdent raw clean) ->
        let
          rootCrate =
            if isRoot && raw == clean then Set.singleton clean else Set.empty
        in case at (idx0 + 1) of
          Just (TokPunct "::") ->
            let sub = parseBranch (idx0 + 2) false (Just clean)
            in { next: sub.next, crates: Set.union rootCrate sub.crates, imported: sub.imported }
          Just (TokIdent "as" _) ->
            case at (idx0 + 2) of
              Just (TokIdent _ alias) ->
                { next: idx0 + 3, crates: rootCrate, imported: Set.singleton alias }
              _ ->
                { next: idx0 + 2, crates: rootCrate, imported: Set.empty }
          _ ->
            let
              leaf =
                if clean == "self" then
                  case parentSeg of
                    Just p -> Set.singleton p
                    Nothing -> Set.empty
                else if isRoot then
                  -- Bare `use foo;` imports `foo` itself as a crate.
                  Set.empty
                else
                  Set.singleton clean
            in { next: idx0 + 1, crates: rootCrate, imported: leaf }
      _ ->
        { next: idx0 + 1, crates: Set.empty, imported: Set.empty }

  parseGroup idx isRoot parentSeg cratesAcc impAcc
    | idx >= end = { next: idx, crates: cratesAcc, imported: impAcc }
    | otherwise = case at idx of
        Just (TokPunct "}") -> { next: idx + 1, crates: cratesAcc, imported: impAcc }
        Just (TokPunct ",") -> parseGroup (idx + 1) isRoot parentSeg cratesAcc impAcc
        _ ->
          let
            r = parseBranch idx isRoot parentSeg
            nextIdx = if r.next <= idx then idx + 1 else r.next
          in parseGroup nextIdx isRoot parentSeg (Set.union cratesAcc r.crates) (Set.union impAcc r.imported)

-- | Scan qualified paths `<ident>::<ident>` outside `use` statements and lint
-- | attributes (`#[allow(...)]`, `#[warn(...)]`, etc.).
collectQualifiedPaths :: Array Token -> Set String -> Set String
collectQualifiedPaths toks excluded = go 0 Set.empty
  where
  len = Array.length toks
  at i = map _.kind (Array.index toks i)

  go i acc
    | i >= len = acc
    | otherwise = case at i of
        -- Skip `use ...;` statements (already handled by `parseUseTree`).
        Just (TokIdent "use" _) ->
          go (skipUntilSemi (i + 1)) acc
        -- Skip lint attribute arguments (`#[allow(clippy::...)]` etc.).
        Just (TokPunct "#") ->
          case skipLintAttr i of
            Just nextIdx -> go nextIdx acc
            Nothing -> go (i + 1) acc
        Just (TokIdent raw clean) | raw == clean ->
          case at (i + 1), at (i + 2) of
            Just (TokPunct "::"), Just (TokIdent _ _) ->
              let
                prev = if i > 0 then at (i - 1) else Nothing
                prev2 = if i > 1 then at (i - 2) else Nothing
                isContinuation = case prev of
                  Just (TokPunct ".") -> true
                  Just (TokPunct "::") -> isPathContinuationToken prev2
                  _ -> false
                acc' =
                  if not isContinuation && not (Set.member clean excluded) then
                    Set.insert clean acc
                  else
                    acc
              in go (i + 1) acc'
            _, _ -> go (i + 1) acc
        _ -> go (i + 1) acc

  skipUntilSemi idx
    | idx >= len = len
    | otherwise = case at idx of
        Just (TokPunct ";") -> idx + 1
        _ -> skipUntilSemi (idx + 1)

  skipLintAttr idx =
    let
      bracketIdx = if at (idx + 1) == Just (TokPunct "!") then idx + 2 else idx + 1
    in case at bracketIdx, at (bracketIdx + 1) of
      Just (TokPunct "["), Just (TokIdent attr _) | isLintAttr attr ->
        Just (skipBalanced bracketIdx "[" "]")
      _, _ -> Nothing

  skipBalanced idx open close = loop (idx + 1) 1
    where
    loop k depth
      | k >= len || depth <= 0 = k
      | at k == Just (TokPunct open) = loop (k + 1) (depth + 1)
      | at k == Just (TokPunct close) = loop (k + 1) (depth - 1)
      | otherwise = loop (k + 1) depth

isPathContinuationToken :: Maybe TokKind -> Boolean
isPathContinuationToken = case _ of
  Just (TokIdent _ _) -> true
  Just (TokPunct ">") -> true
  Just (TokPunct ")") -> true
  Just (TokPunct "]") -> true
  _ -> false

isLintAttr :: String -> Boolean
isLintAttr = case _ of
  "allow" -> true
  "warn" -> true
  "deny" -> true
  "forbid" -> true
  "expect" -> true
  _ -> false

isCandidateCrate :: String -> Boolean
isCandidateCrate ident =
  case SCU.charAt 0 ident of
    Just c | c >= 'a' && c <= 'z' ->
      not (Set.member ident ignoredPrefixes)
        && not (isGeneratedGroupCrate ident)
    _ -> false

isGeneratedGroupCrate :: String -> Boolean
isGeneratedGroupCrate ident =
  case String.stripPrefix (Pattern "purs_g") ident of
    Just rest -> not (String.null rest) && Array.all (\c -> c >= '0' && c <= '9') (SCU.toCharArray rest)
    Nothing -> false

ignoredPrefixes :: Set String
ignoredPrefixes = Set.fromFoldable
  [ -- Rust standard & module keywords
    "std", "core", "alloc", "self", "super", "crate", "proc_macro", "test"
  , -- Rust keywords
    "as", "async", "await", "box", "break", "const", "continue", "dyn", "else"
  , "enum", "extern", "false", "fn", "for", "if", "impl", "in", "let", "loop"
  , "macro_rules", "match", "mod", "move", "mut", "pub", "ref", "return"
  , "static", "struct", "trait", "true", "type", "union", "unsafe", "use"
  , "where", "while"
  , -- Rust primitive types
    "bool", "char", "str"
  , "i8", "i16", "i32", "i64", "i128", "isize"
  , "u8", "u16", "u32", "u64", "u128", "usize"
  , "f32", "f64"
  , -- Purust runtime & internal prelude modules
    "purust_core", "perceus_ptr", "microtasks", "aff", "fast_exn"
  , "typed", "module_values", "church_dispatch"
  , -- Compiler / lint tool namespaces
    "clippy", "rustdoc", "miri", "rustc"
  ]
