-- | Emits the Cargo workspace manifest, per-module crates, and `src/main.rs` entrypoint.
module Purust.Workspace (GeneratedModule, emitWorkspace) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Node.FS.Sync as FS
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..))
import Purust.CodeGen (codegenPreludeWithRenamesAndLayouts)
import Purust.Dependencies as Dependencies
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, valueEnumFieldsFromLayouts)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.Runtime (writeRuntime, writeTextFileIfChanged, runtimeDependency, microtasksSource)
import Purust.Threading (threadedRust, threadedPrelude)

type GeneratedModule = { code :: String, imports :: Array String, cargo :: String }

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
  outExists <- FS.exists outDir
  when (not outExists) (FS.mkdir outDir)
  srcExists <- FS.exists (outDir <> "/src")
  when (not srcExists) (FS.mkdir (outDir <> "/src"))
  writeRuntime outDir

  let finalTcMap = Dependencies.transitiveImports
        (map (\generated -> Set.fromFoldable generated.imports) allModules)

  let preludeRsContent = (if threaded then threadedPrelude else identity) (codegenPreludeWithRenamesAndLayouts fieldRenameMap typedRecordLayouts allShapes)

  let mainModuleSanitized = String.replaceAll (Pattern ".") (Replacement "_") mainModule
  -- AOT spec discovery: when the discovery module is part of the program,
  -- every module exporting a nullary `spec` value is registered in the
  -- generated main. The runtime pattern filter keeps the upstream contract
  -- (any module name matching the pattern), so new fixtures are picked up
  -- by rebuilding alone.
  let specModules =
        if Map.member "Test_Spec_Discovery" allModules then
          Array.mapMaybe
            (\(Module mod) ->
              let dotted = unwrap mod.name
                  key = String.replaceAll (Pattern ".") (Replacement "_") dotted
                  hasAccessor = case Map.lookup key allModules of
                    Just generated -> String.contains (Pattern ("pub fn " <> key <> "_spec()")) generated.code
                    Nothing -> false
              in if key /= "Test_Spec_Discovery"
                   && Array.elem (Ident "spec") mod.exports
                   && hasAccessor
                 then Just (Tuple dotted key)
                 else Nothing)
            (List.toUnfoldable finalModules :: Array (Module Ann))
        else []
  let registrationDeps =
        if Array.null specModules then ""
        else "Purs_Test_Spec_Discovery = { path = \"Purs_Test_Spec_Discovery\" }\n"
          <> String.joinWith "" (map (\(Tuple _ key) -> "Purs_" <> key <> " = { path = \"Purs_" <> key <> "\" }\n") specModules)
  let registrations = String.joinWith "" (map (\(Tuple dotted key) ->
        "    Purs_Test_Spec_Discovery::purust_register_spec(" <> show dotted <> ".to_string(), || purust_core::Value::Class(std::rc::Rc::new(Purs_" <> key <> "::" <> key <> "_spec())));\n"
      ) specModules)
  let workspaceMembers = "\"perceus_ptr\", \"purust_core\", " <> String.joinWith ", " (map (\(Tuple k _) -> "\"Purs_" <> k <> "\"") (Map.toUnfoldable allModules :: Array (Tuple String GeneratedModule)))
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
  let rootCargoToml = "[workspace]\nmembers = [\n  " <> workspaceMembers <> "\n]\n\n[package]\nname = \"purust_output\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[profile.release]\ndebug = false\nopt-level = 3\nlto = \"thin\"\n\n[dependencies]\nmimalloc = \"0.1.32\"\nPurs_" <> mainModuleSanitized <> " = { path = \"Purs_" <> mainModuleSanitized <> "\" }\npurust_core = { path = \"purust_core\" }\n" <> registrationDeps <> valueEnumDeps <> runtimeDependency threaded "perceus_ptr"
  writeTextFileIfChanged (outDir <> "/Cargo.toml") (configureThreading threaded (rootCargoToml <> affDependency))

  -- `main :: Unit -> Unit` (an `Effect Unit` is opaque, but the tests of
  -- `prelude` use `Unit -> Unit` aliases) is generated as a native Rust
  -- function, while `Effect Unit` is a curried value. Pick the matching call.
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
  writeTextFileIfChanged (coreDir <> "/Cargo.toml") $ configureThreading threaded ("[package]\nname = \"purust_core\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> runtimeDependency threaded "../perceus_ptr" <> "fancy-regex = \"0.13\"\n")
  writeTextFileIfChanged (coreDir <> "/src/lib.rs") (preludeRsContent <> "\npub mod microtasks {\n"
    <> (if threaded then threadedRust microtasksSource else microtasksSource) <> "\n}\n")

  foldl (\eff (Tuple k { code: v, cargo }) -> eff *> do
    let modDir = outDir <> "/Purs_" <> k
    modExists <- FS.exists modDir
    when (not modExists) do
      FS.mkdir modDir
      FS.mkdir (modDir <> "/src")
    -- A crate never depends on itself: specialization can introduce
    -- same-module references that the import collector reports as imports.
    -- The rest of the collected set stays untouched; glob imports make a
    -- narrower filter unsound, since symbols arrive unqualified.
    let modDepSet = Set.delete k (fromMaybe Set.empty (Map.lookup k finalTcMap))
        modDepList = Set.toUnfoldable modDepSet :: Array String
        regexAutomataDep = if k == "Data_String_Regex" then "regex-automata = { version = \"0.4\", default-features = false, features = [\"alloc\", \"syntax\", \"meta\", \"nfa\", \"dfa\", \"hybrid\"] }\n" else ""
        modDeps = "purust_core = { path = \"../purust_core\" }\n" <> runtimeDependency threaded "../perceus_ptr" <> "fancy-regex = \"0.13\"\n" <> regexAutomataDep <> String.joinWith "\n" (map (\i -> "Purs_" <> i <> " = { path = \"../Purs_" <> i <> "\" }") modDepList)
    let modCargoToml = "[package]\nname = \"Purs_" <> k <> "\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> modDeps
    writeTextFileIfChanged (modDir <> "/Cargo.toml") (configureThreading threaded (modCargoToml <> (if cargo == "" then "" else "\n" <> cargo)))
    let transImps = modDepList
    let newImportsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") transImps)
    let finalCode = String.replace (Pattern "use purust_core::*;\n") (Replacement ("use purust_core::*;\n" <> newImportsRust <> "\n")) v
    writeTextFileIfChanged (modDir <> "/src/lib.rs") ((if threaded then threadedRust else identity) finalCode)
  ) (pure unit) (Map.toUnfoldable allModules :: Array (Tuple String GeneratedModule))

configureThreading :: Boolean -> String -> String
configureThreading false = identity
configureThreading true =
  String.replaceAll (Pattern "[dependencies]\n")
    (Replacement "[dependencies]\ntokio = { version = \"1.53.1\", features = [\"rt-multi-thread\", \"time\", \"sync\", \"macros\"] }\n")
