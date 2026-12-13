-- | Emits the Cargo workspace manifest, per-module crates, and `src/main.rs` entrypoint.
module Purust.Workspace
  ( GeneratedModule
  , WorkspaceModule(..)
  , WrittenCrateShas
  , emitWorkspace
  , emitWorkspaceIncremental
  ) where

import Prelude

import Data.Array as Array
import Data.FunctorWithIndex (mapWithIndex)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Module(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), TypedRecordLayouts, valueEnumFieldsFromLayouts)
import Purust.Cache.Bin as Bin
import Purust.CodeGen.TypeRepr (codegenPreludeWithRenamesLayoutsAndUsage)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.Dependencies as Dependencies
import Purust.Parallel as Parallel
import Purust.Runtime (writeRuntime, writeTextFileIfChanged, runtimeDependency, microtasksSource)
import Purust.Threading (directRustDeps, parseCoreUsageTokens, scanPurustCoreUsageRaw, threadedRust, threadedPrelude)

type GeneratedModule = { code :: String, imports :: Array String, cargo :: String }

data WorkspaceModule
  = FreshModule GeneratedModule (Array String) Boolean
  | CachedOnDisk
      { crateImports :: Array String
      , cargo :: String
      , coreUsageTokens :: Array String
      , hasSpecAccessor :: Boolean
      , hasFfi :: Boolean
      , exports :: Array String
      , dottedName :: String
      }

type WrittenCrateShas =
  { libRsSha :: String
  , cargoTomlSha :: String
  }

emitWorkspace ::
  { outDir :: String
  , threaded :: Boolean
  , mainModule :: String
  , fieldRenameMap :: Map.Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  , allShapes :: Array String
  , globalArities :: Map.Map String ExprType
  , finalModules :: List.List (Module Ann)
  , allModules :: Map.Map String GeneratedModule
  } -> Effect Unit
emitWorkspace { outDir, threaded, mainModule, fieldRenameMap, typedRecordLayouts, allShapes, globalArities, finalModules, allModules } = do
  let
    metaByKey = Map.fromFoldable $ map (\(Module mod) ->
      let dotted = unwrap mod.name
          key = String.replaceAll (Pattern ".") (Replacement "_") dotted
      in Tuple key { dotted, exports: map unwrap mod.exports, hasFfi: not (Map.isEmpty mod.foreign) }
    ) (List.toUnfoldable finalModules :: Array (Module Ann))
    wsMods = mapWithIndex (\k gen ->
      let hasFfi = fromMaybe true (map _.hasFfi (Map.lookup k metaByKey))
      in FreshModule gen (scanPurustCoreUsageRaw [ gen.code ]) hasFfi
    ) allModules
  void $ emitWorkspaceIncremental
    { outDir
    , threaded
    , mainModule
    , fieldRenameMap
    , typedRecordLayouts
    , allShapes
    , globalArities
    , moduleExports: map (\m -> { dotted: m.dotted, exports: m.exports }) metaByKey
    , allModules: wsMods
    }

emitWorkspaceIncremental ::
  { outDir :: String
  , threaded :: Boolean
  , mainModule :: String
  , fieldRenameMap :: Map.Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  , allShapes :: Array String
  , globalArities :: Map.Map String ExprType
  , moduleExports :: Map.Map String { dotted :: String, exports :: Array String }
  , allModules :: Map.Map String WorkspaceModule
  } -> Effect (Map.Map String WrittenCrateShas)
emitWorkspaceIncremental { outDir, threaded, mainModule, fieldRenameMap, typedRecordLayouts, allShapes, globalArities, moduleExports, allModules } = do
  outExists <- FS.exists outDir
  when (not outExists) (FS.mkdir outDir)
  srcExists <- FS.exists (outDir <> "/src")
  when (not srcExists) (FS.mkdir (outDir <> "/src"))
  writeRuntime outDir

  let
    importsOf = case _ of
      FreshModule g _ _ -> Set.fromFoldable g.imports
      CachedOnDisk c -> Set.fromFoldable c.crateImports
    finalTcMap = Dependencies.transitiveImports (map importsOf allModules)
    allModuleEntries = Map.toUnfoldable allModules :: Array (Tuple String WorkspaceModule)
    allCoreTokens = Array.sort <<< Array.nub $ Array.concatMap (\(Tuple _ wm) -> case wm of
      FreshModule _ toks _ -> toks
      CachedOnDisk c -> c.coreUsageTokens
    ) allModuleEntries
    coreUsage = parseCoreUsageTokens allCoreTokens

  let mainModuleSanitized = String.replaceAll (Pattern ".") (Replacement "_") mainModule
  let specModules =
        if Map.member "Test_Spec_Discovery" allModules then
          Array.mapMaybe
            (\(Tuple key wm) ->
              let
                info = case wm of
                  CachedOnDisk c -> Just { dotted: c.dottedName, exports: c.exports, hasAccessor: c.hasSpecAccessor }
                  FreshModule g _ _ -> map (\me ->
                    { dotted: me.dotted
                    , exports: me.exports
                    , hasAccessor: String.contains (Pattern ("pub fn " <> key <> "_spec()")) g.code
                    }) (Map.lookup key moduleExports)
              in case info of
                Just r | key /= "Test_Spec_Discovery" && Array.elem "spec" r.exports && r.hasAccessor ->
                  Just (Tuple r.dotted key)
                _ -> Nothing
            )
            allModuleEntries
        else []
  let registrationDeps =
        if Array.null specModules then ""
        else "Purs_Test_Spec_Discovery = { path = \"Purs_Test_Spec_Discovery\" }\n"
          <> String.joinWith "" (map (\(Tuple _ key) -> "Purs_" <> key <> " = { path = \"Purs_" <> key <> "\" }\n") specModules)
  let registrations = String.joinWith "" (map (\(Tuple dotted key) ->
        "    Purs_Test_Spec_Discovery::purust_register_spec(" <> show dotted <> ".to_string(), || purust_core::Value::Class(std::rc::Rc::new(Purs_" <> key <> "::" <> key <> "_spec())));\n"
      ) specModules)
  let workspaceMembers = "\"perceus_ptr\", \"purust_core\", " <> String.joinWith ", " (map (\(Tuple k _) -> "\"Purs_" <> k <> "\"") allModuleEntries)
  let runsAff = threaded && Map.member "Effect_Aff" allModules
  let affDependency = if runsAff then "Purs_Effect_Aff = { path = \"Purs_Effect_Aff\" }\n" else ""
  let usedValueEnums = valueEnumFieldsFromLayouts typedRecordLayouts
  let alreadyRootDeps = Set.fromFoldable $
        [ mainModuleSanitized ]
          <> (if Array.null specModules then [] else [ "Test_Spec_Discovery" ] <> map (\(Tuple _ key) -> key) specModules)
          <> (if runsAff then [ "Effect_Aff" ] else [])
  let valueEnumDepMods = Array.fromFoldable $ Set.difference
        (Set.fromFoldable (Array.filter (\m -> Map.member m allModules) (map _.modName usedValueEnums)))
        alreadyRootDeps
  let valueEnumDeps = String.joinWith "" (map (\m -> "Purs_" <> m <> " = { path = \"Purs_" <> m <> "\" }\n") valueEnumDepMods)
  let valueEnumInit =
        if Array.null usedValueEnums then ""
        else
          let boxers = String.joinWith ", " (map (\e -> "Purs_" <> e.modName <> "::" <> sanitizeIdentPure e.enumName <> "::__purust_box_u8") usedValueEnums)
              unboxers = String.joinWith ", " (map (\e -> "Purs_" <> e.modName <> "::" <> sanitizeIdentPure e.enumName <> "::__purust_unbox_u8") usedValueEnums)
          in "    purust_core::__purust_init_value_enums([" <> boxers <> "], [" <> unboxers <> "]);\n"
  let ltoLine = if Map.size allModules <= 512 then "lto = \"thin\"\n" else ""
  let rootCargoToml = "[workspace]\nmembers = [\n  " <> workspaceMembers <> "\n]\n\n[package]\nname = \"purust_output\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[profile.dev]\ndebug = false\n\n[profile.release]\ndebug = false\nopt-level = 3\n" <> ltoLine <> "\n[dependencies]\nmimalloc = \"0.1.32\"\nPurs_" <> mainModuleSanitized <> " = { path = \"Purs_" <> mainModuleSanitized <> "\" }\npurust_core = { path = \"purust_core\" }\n" <> registrationDeps <> valueEnumDeps <> runtimeDependency threaded "perceus_ptr"
  writeTextFileIfChanged (outDir <> "/Cargo.toml") (rootCargoToml <> affDependency)

  let nativeMain = case Map.lookup (mainModuleSanitized <> "_main") globalArities of
        Just (Func [ Unit ] _) -> true
        _ -> false
  let runMain = if nativeMain
        then "Purs_" <> mainModuleSanitized <> "::main(())"
        else "let _effect = Purs_" <> mainModuleSanitized <> "::main();\n    (_effect.unwrap_func1())(purust_core::Value::Unit)"
  let mainBody = if runsAff then "Purs_Effect_Aff::purust_aff_run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
        else "purust_core::microtasks::run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
  let mainEntry =
        "#[global_allocator]\nstatic GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;\n\n"
        <> "fn main() {\n"
        <> valueEnumInit
        <> "    // Deeply recursive PureScript programs (and their drops) need more than\n"
        <> "    // the platform default; run on a thread with a large, configurable stack.\n"
        <> "    let stack_size = std::env::var(\"PURUST_STACK_SIZE\")\n"
        <> "        .ok()\n"
        <> "        .and_then(|value| value.parse::<usize>().ok())\n"
        <> "        .filter(|size| *size > 0)\n"
        <> "        .unwrap_or(1024 * 1024 * 1024);\n"
        <> "    let failed = std::thread::Builder::new()\n"
        <> "        .name(\"purust-main\".to_owned())\n"
        <> "        .stack_size(stack_size)\n"
        <> "        .spawn(move || {\n"
        <> "            purust_core::microtasks::run_program_guarded(|| {\n            " <> mainBody <> "\n            })\n"
        <> "        })\n"
        <> "        .expect(\"failed to start the program thread\")\n"
        <> "        .join()\n"
        <> "        .is_err();\n"
        <> "    if failed {\n"
        <> "        std::process::exit(101);\n"
        <> "    }\n"
        <> "    purust_core::microtasks::finish_process();\n"
        <> "}\n"
  writeTextFileIfChanged (outDir <> "/src/main.rs") (if threaded then threadedRust mainEntry else mainEntry)

  let coreDir = outDir <> "/purust_core"
  coreExists <- FS.exists coreDir
  when (not coreExists) do
    FS.mkdir coreDir
    FS.mkdir (coreDir <> "/src")
  writeTextFileIfChanged (coreDir <> "/Cargo.toml") ("[package]\nname = \"purust_core\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> runtimeDependency threaded "../perceus_ptr")
  exeFp <- Bin.exeFingerprint
  let coreLibPath = coreDir <> "/src/lib.rs"
      coreStampPath = coreDir <> "/.purust-core.sha"
      coreInputHash = hashCoreInputs exeFp threaded allCoreTokens fieldRenameMap typedRecordLayouts allShapes
  coreLibExists <- FS.exists coreLibPath
  coreStampMatches <- if coreLibExists then do
      stampExists <- FS.exists coreStampPath
      if stampExists then (_ == coreInputHash) <$> FS.readTextFile UTF8 coreStampPath
      else pure false
    else pure false
  when (not coreStampMatches) do
    let preludeRsContent = (if threaded then threadedPrelude else identity) (codegenPreludeWithRenamesLayoutsAndUsage (Just coreUsage) fieldRenameMap typedRecordLayouts allShapes)
    writeTextFileIfChanged coreLibPath (preludeRsContent <> "\npub mod microtasks {\n"
      <> (if threaded then threadedRust microtasksSource else microtasksSource) <> "\n}\n")
    FS.writeTextFile UTF8 coreStampPath coreInputHash

  jobs <- Parallel.defaultJobs
  let freshEntries = Array.mapMaybe (\(Tuple k wm) -> case wm of
        FreshModule g _ hasFfi -> Just { key: k, generated: g, hasFfi }
        CachedOnDisk _ -> Nothing
      ) allModuleEntries
  written <- Parallel.parMapEffect jobs (\{ key: k, generated: { code: v, imports: rawImps, cargo }, hasFfi } -> do
    let modDir = outDir <> "/Purs_" <> k
    modExists <- FS.exists modDir
    when (not modExists) do
      FS.mkdir modDir
      FS.mkdir (modDir <> "/src")
    -- Keep only direct crate dependencies (guaranteed acyclic by intersecting
    -- with the transitive closure `finalTcMap`, and exact via `directRustDeps`).
    -- Non-FFI generated Rust always qualifies cross-crate items, so unused
    -- PureScript imports can be dropped from Cargo.toml `[dependencies]`.
    let tcDepSet = Set.delete k (fromMaybe Set.empty (Map.lookup k finalTcMap))
        tcDepList = Set.toUnfoldable tcDepSet :: Array String
        usedDirect = Set.fromFoldable (directRustDeps tcDepList v)
        keptRaw = if hasFfi then Set.intersection tcDepSet (Set.fromFoldable rawImps) else Set.empty
        modDepList = Set.toUnfoldable (Set.union usedDirect keptRaw) :: Array String
        needsFancyRegex = String.contains (Pattern "fancy_regex") v
        needsTokio = threaded && String.contains (Pattern "tokio") v && not (String.contains (Pattern "tokio =") cargo)
        fancyRegexDep = if needsFancyRegex then "fancy-regex = \"0.13\"\n" else ""
        regexAutomataDep = if k == "Data_String_Regex" then "regex-automata = { version = \"0.4\", default-features = false, features = [\"alloc\", \"syntax\", \"meta\", \"nfa\", \"dfa\", \"hybrid\"] }\n" else ""
        modDeps = "purust_core = { path = \"../purust_core\" }\n" <> runtimeDependency threaded "../perceus_ptr" <> fancyRegexDep <> regexAutomataDep <> String.joinWith "\n" (map (\i -> "Purs_" <> i <> " = { path = \"../Purs_" <> i <> "\" }") modDepList)
        modCargoToml = configureThreading needsTokio ("[package]\nname = \"Purs_" <> k <> "\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> modDeps <> (if cargo == "" then "" else "\n" <> cargo))
    writeTextFileIfChanged (modDir <> "/Cargo.toml") modCargoToml
    let newImportsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") modDepList)
        strippedV = stripExistingPursImports v
        finalCode = (if threaded then threadedRust else identity)
          (String.replace (Pattern "use purust_core::*;\n") (Replacement ("use purust_core::*;\n" <> newImportsRust <> "\n")) strippedV)
    writeTextFileIfChanged (modDir <> "/src/lib.rs") finalCode
    pure $ Tuple k { libRsSha: Bin.sha256Utf8 finalCode, cargoTomlSha: Bin.sha256Utf8 modCargoToml }
  ) freshEntries
  pure (Map.fromFoldable written)

hashCoreInputs
  :: String
  -> Boolean
  -> Array String
  -> Map.Map String String
  -> TypedRecordLayouts
  -> Array String
  -> String
hashCoreInputs exeFp threaded tokens fieldRenameMap typedRecordLayouts allShapes =
  let
    renStr = String.joinWith "," $ map (\(Tuple k v) -> k <> "=" <> v) (Map.toUnfoldable fieldRenameMap :: Array _)
    kindTag = case _ of
      FieldInt -> "I"
      FieldNumber -> "N"
      FieldBoolean -> "B"
      FieldChar -> "C"
      FieldValueEnum mn en id_ -> "E:" <> mn <> ":" <> en <> ":" <> show id_
    layoutsStr = String.joinWith ";" $ map (\(Tuple sn fm) ->
      sn <> ":" <> String.joinWith "," (map (\(Tuple f fk) -> f <> "=" <> kindTag fk) (Map.toUnfoldable fm :: Array _))
    ) (Map.toUnfoldable typedRecordLayouts :: Array _)
  in
    Bin.sha256Utf8 $ String.joinWith "\x00"
      [ "core-v2"
      , exeFp
      , show threaded
      , String.joinWith "," tokens
      , renStr
      , layoutsStr
      , String.joinWith ";" allShapes
      ]

stripExistingPursImports :: String -> String
stripExistingPursImports src =
  String.joinWith "\n" (Array.filter (\l -> not (String.indexOf (Pattern "use Purs_") l == Just 0 && String.contains (Pattern "::*;") l)) (String.split (Pattern "\n") src))

configureThreading :: Boolean -> String -> String
configureThreading false = identity
configureThreading true =
  String.replaceAll (Pattern "[dependencies]\n")
    (Replacement "[dependencies]\ntokio = { version = \"1.53.1\", features = [\"rt-multi-thread\", \"time\", \"sync\", \"macros\"] }\n")
